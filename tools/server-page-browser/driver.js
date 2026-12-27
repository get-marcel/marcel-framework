const observationsKey = "server-page-observations";
const observations = JSON.parse(sessionStorage.getItem(observationsKey) ?? "[]");
const check = (name, actual, expected) => {
  if (JSON.stringify(actual) !== JSON.stringify(expected)) {
    throw new Error(`${name}: ${JSON.stringify(actual)}, expected ${JSON.stringify(expected)}`);
  }
  observations.push(name);
};
const element = (id) => document.getElementById(id);
const nextFrames = () =>
  new Promise((resolve) => requestAnimationFrame(() => requestAnimationFrame(resolve)));
const sleep = (milliseconds) => new Promise((resolve) => setTimeout(resolve, milliseconds));

const root = document.querySelector("[data-marcel-server-page]");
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
const typeName = () => {
  element("name").value = "Bia";
  element("name").focus();
};

const scenarios = {
  untouched: async () => {
    const changes = [];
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
        .filter((change) => change.target.getAttribute(change.attributeName) !== change.oldValue)
        .map((change) => `${change.target.localName} ${change.attributeName}`)
        .sort(),
      ["div data-marcel-server-page", "div id"],
    );
    check("the text is whole", document.querySelector(".greeting").textContent, "Hello, <Ana> & co");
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
    typeName();
    element("story").value = "Then";
    element("subscribed").checked = true;
    element("plan").value = "paid";
    element("large").checked = true;
    element("toppings").options[1].selected = true;
    element("toppings").options[2].selected = true;
    element("opened").open = false;
    element("closed").open = true;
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
      "the controls show it",
      [
        element("name").value,
        element("story").value,
        element("subscribed").checked,
        element("plan").value,
        element("large").checked,
        [...element("toppings").selectedOptions].map((option) => option.value),
      ],
      ["Bia", "Then", true, "paid", true, ["salt", "basil", "chili"]],
    );
    check(
      "what the visitor opened and closed stays",
      [element("opened").open, element("closed").open],
      [false, true],
    );
    check("the focus stays", document.activeElement.id, "name");
  },

  unreachable: async () => {
    typeName();
    await launch();
    window.dispatchEvent(new Event("offline"));
    await nextFrames();
    check(
      "an unreachable server is announced above the server's page",
      [isHeld(), replaced(), element("name").value, root.innerText.includes("offline")],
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
      [isHeld(), element("dish").textContent],
      [true, "Soup"],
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
      [isHeld(), element("dish").textContent, element("name").value],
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

const finish = (status, text) => {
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
