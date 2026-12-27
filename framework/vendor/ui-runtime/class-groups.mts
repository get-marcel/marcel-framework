import { build } from "esbuild";
import { writeFileSync } from "node:fs";

type Test = (value: string) => boolean;
type ThemeGetter = ((theme: unknown) => Configured[]) & { readonly isThemeGetter: true };
type Configured = string | Test | ThemeGetter | Readonly<Record<string, Configured[]>>;

// ClassMerge.scala decodes this shape; change both together.
type Definition =
  | { readonly Part: { readonly part: string } }
  | { readonly Matching: { readonly validator: string } }
  | { readonly Under: { readonly prefix: string; readonly definitions: Definition[] } };

const [themeJson, groupsFile, samplesFile] = process.argv.slice(2);

const bundled = await build({
  stdin: {
    contents: `
      import { getDefaultConfig, mergeConfigs, validators } from "tailwind-merge";
      import { extension } from "./index.ts";
      export const config = mergeConfigs(getDefaultConfig(), extension);
      export { validators };
      export { merge } from "./index.ts";
    `,
    resolveDir: ".",
  },
  define: { frameworkTheme: themeJson },
  bundle: true,
  format: "esm",
  write: false,
});
const { config, validators, merge } = await import(
  `data:text/javascript;base64,${Buffer.from(bundled.outputFiles[0].text).toString("base64")}`
);

const nameOf = new Map<unknown, string>(
  Object.entries(validators).map(([name, test]) => [test, name]),
);
const isThemeGetter = (definition: Configured): definition is ThemeGetter =>
  typeof definition === "function" && "isThemeGetter" in definition;

const described = (definitions: Configured[]): Definition[] =>
  definitions.flatMap((definition) => {
    if (typeof definition === "string") return [{ Part: { part: definition } }];
    if (isThemeGetter(definition)) return described(definition(config.theme));
    if (typeof definition === "function") {
      const validator = nameOf.get(definition);
      if (!validator) throw new Error(`unnamed validator: ${definition}`);
      return [{ Matching: { validator } }];
    }
    return Object.entries(definition).map(([prefix, nested]) => ({
      Under: { prefix, definitions: described(nested) },
    }));
  });

const groups = Object.entries<Configured[]>(config.classGroups).map(([id, definitions]) => ({
  id,
  definitions: described(definitions),
  conflicts: config.conflictingClassGroups[id] ?? [],
  postfixConflicts: config.conflictingClassGroupModifiers[id] ?? [],
}));

const examples: Readonly<Record<string, string[]>> = {
  isAny: ["anything", "red-500/50"],
  isLength: ["4", "1.5", "px", "full", "1/2"],
  isArbitraryLength: ["[3px]", "[length:var(--x)]", "[calc(1px+2px)]"],
  isArbitraryNumber: ["[450]", "[number:var(--x)]"],
  isArbitraryPosition: ["[position:10px]"],
  isArbitraryShadow: ["[0_1px_2px_red]", "[inset_0_1px_0,inset_0_-1px_0]"],
  isArbitrarySize: ["[length:200px_100px]", "[size:10px]", "[percentage:10%]"],
  isArbitraryImage: ["[url(a.png)]", "[linear-gradient(to_right,red,blue)]"],
  isArbitraryValue: ["[anything]", "[color:red]"],
  isInteger: ["3", "-1"],
  isNumber: ["2.5", "90"],
  isPercent: ["10%", "2.5%"],
  isTshirtSize: ["sm", "2xl"],
};
const examplesOf = (validator: string): string[] => {
  const found = examples[validator];
  if (found === undefined) throw new Error(`no example for the validator ${validator}`);
  return found;
};
const spelled = (prefix: string, definitions: Definition[]): string[] =>
  definitions.flatMap((definition) => {
    const join = (part: string): string => [prefix, part].filter(Boolean).join("-");
    if ("Part" in definition) return [join(definition.Part.part)];
    if ("Matching" in definition) return examplesOf(definition.Matching.validator).map(join);
    return spelled(join(definition.Under.prefix), definition.Under.definitions);
  });
const classes = [...new Set(groups.flatMap(({ definitions }) => spelled("", definitions)))];

// A fixed generator keeps the committed file the same on every build.
let seed = 7;
const next = (bound: number): number => {
  seed = (seed * 1103515245 + 12345) % 2147483648;
  return Math.floor((seed / 2147483648) * bound);
};
const decorated = (name: string): string => {
  const variants = ["", "", "", "hover:", "md:", "md:hover:", "hover:md:", "[&>svg]:", "data-[a=b]:"];
  const spelling = ["", "", "", "!", "-"][next(5)] + name;
  return variants[next(variants.length)] + spelling;
};
const unrelated = ["my-app-class", "[mask:none]", "[mask:url(a:b)]", "text-lg/7", "group", "-"];
const samples: { classes: string; merged: string }[] = [];
for (let start = 0; start < classes.length; start += 7) {
  const near = classes.slice(Math.max(0, start - 5), start + 7);
  const line = Array.from({ length: 7 }, () => near[next(near.length)]);
  line.push(classes[next(classes.length)], unrelated[next(unrelated.length)]);
  const names = line.map(decorated).join(" ");
  samples.push({ classes: names, merged: merge(names) });
}

const lines = (items: readonly unknown[]): string => `[\n${items.map((item) => JSON.stringify(item)).join(",\n")}\n]\n`;
writeFileSync(groupsFile, lines(groups));
writeFileSync(samplesFile, lines(samples));
