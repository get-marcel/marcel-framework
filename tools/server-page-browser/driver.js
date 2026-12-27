// Shows the server's page, uses it as a visitor would, then starts the app.
const observations = [];
const check = (name, actual, expected) => {
  if (JSON.stringify(actual) !== JSON.stringify(expected)) {
    throw new Error(`${name}: ${JSON.stringify(actual)}, expected ${JSON.stringify(expected)}`);
  }
  observations.push(name);
};
const finish = (status, text) => {
  document.getElementById("result").textContent = text;
  document.body.dataset.status = status;
};
const element = (id) => document.getElementById(id);
const nextFrames = () =>
  new Promise((resolve) => requestAnimationFrame(() => requestAnimationFrame(resolve)));

const start = async (visit) => {
  // Only the parser that reads a response handles text as a page load does.
  const parsed = document.implementation.createHTMLDocument("");
  parsed.write(`<body>${ServerPageFixture.serverHtml()}`);
  parsed.close();
  const root = document.importNode(parsed.getElementById("root"), true);
  document.querySelector("main").replaceChildren(root);
  const nodes = [...root.querySelectorAll("*")];
  visit();
  const changes = [];
  const observer = new MutationObserver((records) => changes.push(...records));
  const adopted = new Promise((resolve) =>
    document.addEventListener("marcel:page-adopted", resolve, { once: true }),
  );
  ServerPageFixture.launch(root);
  observer.observe(document.querySelector("main"), {
    attributeOldValue: true,
    childList: true,
    subtree: true,
  });
  await adopted;
  await nextFrames();
  observer.disconnect();
  return { nodes, changes };
};

const run = async () => {
  const untouched = await start(() => {});
  check(
    "an untouched page keeps every element",
    untouched.nodes.every((node) => node.isConnected),
    true,
  );
  check(
    "an untouched page changes only its marks",
    untouched.changes
      .filter((change) => change.type === "attributes")
      .filter((change) => change.target.getAttribute(change.attributeName) !== change.oldValue)
      .map((change) => `${change.target.localName} ${change.attributeName}`)
      .sort(),
    ["div data-marcel-server-page", "div id"],
  );
  check("the text is whole", document.querySelector(".greeting").textContent, "Hello, <Ana> & co");
  check("the first model", element("model").textContent, "|\nOnce <b>|false|free|small|0");
  element("click").click();
  await nextFrames();
  check("a click reaches the app", element("model").textContent, "|\nOnce <b>|false|free|small|1");
};

const runVisited = async () => {
  const visited = await start(() => {
    element("name").value = "Bia";
    element("story").value = "Then";
    element("subscribed").checked = true;
    element("plan").value = "paid";
    element("large").checked = true;
    element("name").focus();
  });
  check(
    "a used page keeps every element",
    visited.nodes.every((node) => node.isConnected),
    true,
  );
  check("the app learns what was entered", element("model").textContent, "Bia|Then|true|paid|large|0");
  check(
    "the controls show it",
    [
      element("name").value,
      element("story").value,
      element("subscribed").checked,
      element("plan").value,
      element("large").checked,
    ],
    ["Bia", "Then", true, "paid", true],
  );
  check("the focus stays", document.activeElement.id, "name");
};

run()
  .then(runVisited)
  .then(
    () => finish("passed", observations.join("\n")),
    (error) => finish("failed", String(error)),
  );
