declare const ServerPageFixture: { launch(root: Element): void };
declare const gates: Readonly<Record<"rows" | "dish", { open: () => void }>>;

const observationsKey = "server-page-observations";
const observations: string[] = JSON.parse(sessionStorage.getItem(observationsKey) ?? "[]");
const check = (name: string, actual: unknown, expected: unknown): void => {
  if (JSON.stringify(actual) !== JSON.stringify(expected)) {
    throw new Error(`${name}: ${JSON.stringify(actual)}, expected ${JSON.stringify(expected)}`);
  }
  observations.push(name);
};
const element = <E extends HTMLElement>(id: string): E => {
  const found = document.getElementById(id);
  if (found === null) throw new Error(`no element ${id}`);
  return found as E;
};
const input = (id: string) => element<HTMLInputElement>(id);
const select = (id: string) => element<HTMLSelectElement>(id);
const details = (id: string) => element<HTMLDetailsElement>(id);
const nextFrames = () =>
  new Promise((resolve) => requestAnimationFrame(() => requestAnimationFrame(resolve)));
const sleep = (milliseconds: number) => new Promise((resolve) => setTimeout(resolve, milliseconds));

const root = document.querySelector<HTMLElement>("[data-marcel-server-page]")!;
const written = [...root.querySelectorAll("article, article *")];
const replaced = () =>
  written.filter((node) => !node.isConnected).map((node) => node.outerHTML);
const isHeld = () => root.hasAttribute("data-marcel-server-page");
const adopted = new Promise((resolve) =>
  document.addEventListener("marcel:page-adopted", resolve, { once: true }),
);
const whenAdopted = async () => {
  await adopted;
  await nextFrames();
};
const launch = async () => {
  ServerPageFixture.launch(root);
  await nextFrames();
};
const type = (id: string, typed: string): void => {
  element(id).focus();
  document.execCommand("insertText", false, typed);
};
const typeName = () => {
  input("name").value = "Bia";
  element("name").focus();
};

const scenarios: Readonly<Record<string, () => Promise<void>>> = {
  untouched: async () => {
    const changes: MutationRecord[] = [];
    const observer = new MutationObserver((records) => changes.push(...records));
    observer.observe(root, { attributes: true, attributeOldValue: true, subtree: true });
    gates.rows.open();
    gates.dish.open();
    await launch();
    await whenAdopted();
    observer.disconnect();
    check("an untouched page keeps every element", replaced(), []);
    check(
      "an untouched page changes only its marks",
      changes
        .map(({ target, attributeName, oldValue }) => ({
          element: target as Element,
          name: attributeName ?? "",
          oldValue,
        }))
        .filter(({ element, name, oldValue }) => element.getAttribute(name) !== oldValue)
        .map(({ element, name }) => `${element.localName} ${name}`)
        .sort(),
      ["div data-marcel-server-page", "div id"],
    );
    check(
      "text that opens with a line break, and a textarea's, is whole",
      [element("recipe").textContent, input("draft").value],
      ["\nOne", "draft"],
    );
    check("controls nobody touched report nothing", element("heard").textContent, "");
    check("a live query's result stays", element("popular").textContent, "Soup, Bread");
    check("the text is whole", document.querySelector(".greeting")?.textContent, "Hello, <Ana> & co");
    check(
      "the app hears what a widget emits as it mounts",
      element("model").textContent,
      "|\nOnce <b>|false|free|small|salt|0|ding",
    );
    element("click").click();
    await nextFrames();
    check(
      "a click reaches the app",
      element("model").textContent,
      "|\nOnce <b>|false|free|small|salt|1|ding",
    );
  },

  used: async () => {
    type("note", "less salt");
    typeName();
    input("story").value = "Then";
    input("subscribed").checked = true;
    select("plan").value = "paid";
    input("large").checked = true;
    select("toppings").options[1].selected = true;
    select("toppings").options[2].selected = true;
    details("opened").open = false;
    details("closed").open = true;
    gates.rows.open();
    gates.dish.open();
    await launch();
    await whenAdopted();
    check("a used page keeps every element", replaced(), []);
    check(
      "the app learns what was entered",
      element("model").textContent,
      "Bia|Then|true|paid|large|basil+chili+salt|0|ding",
    );
    check(
      "a field that was left reports its change",
      element("heard").textContent,
      "note less salt",
    );
    check(
      "the controls show it",
      [
        input("name").value,
        input("story").value,
        input("subscribed").checked,
        select("plan").value,
        input("large").checked,
        [...select("toppings").selectedOptions].map((option) => option.value),
      ],
      ["Bia", "Then", true, "paid", true, ["salt", "basil", "chili"]],
    );
    check(
      "what the visitor opened and closed stays",
      [details("opened").open, details("closed").open],
      [false, true],
    );
    check("the focus stays", document.activeElement?.id, "name");
  },

  stillTyping: async () => {
    type("note", "less");
    gates.rows.open();
    gates.dish.open();
    await launch();
    await whenAdopted();
    check("a field still in use has not changed yet", element("heard").textContent, "");
    element("note").blur();
    await nextFrames();
    check("it reports its change when left", element("heard").textContent, "note less");
  },

  unreachable: async () => {
    typeName();
    await launch();
    window.dispatchEvent(new Event("offline"));
    await nextFrames();
    check(
      "an unreachable server is announced above the server's page",
      [isHeld(), replaced(), input("name").value, root.innerText.includes("offline")],
      [true, [], "Bia", true],
    );
    window.dispatchEvent(new Event("online"));
    gates.rows.open();
    gates.dish.open();
    await whenAdopted();
    check(
      "the page is taken over once the server answers",
      [replaced(), element("model").textContent, root.innerText.includes("offline")],
      [[], "Bia|\nOnce <b>|false|free|small|salt|0|ding", false],
    );
  },

  slow: async () => {
    gates.rows.open();
    await launch();
    await sleep(1000);
    check(
      "a read on its way leaves the server's page",
      [isHeld(), element("dish").textContent, element("popular").textContent],
      [true, "Soup", "Soup, Bread"],
    );
    await whenAdopted();
    check(
      "a read that takes too long shows as loading, alone",
      [element("dish").textContent, element("model").textContent],
      ["loading", "|\nOnce <b>|false|free|small|salt|0|ding"],
    );
    gates.dish.open();
    await sleep(500);
    check("and arrives later", element("dish").textContent, "Soup");
  },

  slowWhileUsed: async () => {
    typeName();
    gates.rows.open();
    await launch();
    await sleep(4000);
    check(
      "a page with something typed waits for every read",
      [isHeld(), element("dish").textContent, input("name").value],
      [true, "Soup", "Bia"],
    );
    gates.dish.open();
    await whenAdopted();
    check(
      "and gives the app what was typed",
      [replaced(), element("model").textContent],
      [[], "Bia|\nOnce <b>|false|free|small|salt|0|ding"],
    );
  },
};

const finish = (status: "passed" | "failed", text: string) => {
  sessionStorage.removeItem(observationsKey);
  element("result").textContent = text;
  document.body.dataset.status = status;
};

const names = Object.keys(scenarios);
const current = location.search.slice(1) || names[0];
scenarios[current]().then(
  () => {
    const next = names[names.indexOf(current) + 1];
    if (next === undefined) return finish("passed", observations.join("\n"));
    sessionStorage.setItem(observationsKey, JSON.stringify(observations));
    location.search = next;
  },
  (error) => finish("failed", `${current}: ${error}`),
);
