import { extendTailwindMerge, validators } from "tailwind-merge";

declare const frameworkTheme: { fontSize: string[]; boxShadow: string[] };

// class-groups.mjs reads it too, for the merge the server runs.
export const extension = {
  extend: {
    classGroups: {
      "font-size": [{ text: frameworkTheme.fontSize }],
      shadow: [{ shadow: frameworkTheme.boxShadow }],
      animate: [{ animate: [validators.isAny] }],
    },
  },
};

export const merge = extendTailwindMerge(extension);
