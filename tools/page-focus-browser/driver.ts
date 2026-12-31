declare const PageFocusFixture: {
  launch(root: Element): void;
  rejectionJson(field: string): string;
};

const passed: string[] = [];
const check = (name: string, actual: unknown, expected: unknown): void => {
  if (JSON.stringify(actual) !== JSON.stringify(expected)) {
    throw new Error(`${name}: ${JSON.stringify(actual)}, expected ${JSON.stringify(expected)}`);
  }
  passed.push(name);
};
const element = <E extends HTMLElement>(id: string): E => {
  const found = document.getElementById(id);
  if (found === null) throw new Error(`no element ${id}`);
  return found as E;
};
const input = (id: string) => element<HTMLInputElement>(id);
const settled = () => new Promise((resolve) => setTimeout(resolve, 150));
const until = async (description: string, holds: () => boolean): Promise<void> => {
  const deadline = performance.now() + 5000;
  while (!holds()) {
    if (performance.now() > deadline) throw new Error(`timed out waiting for ${description}`);
    await settled();
  }
};
const focused = (): string => {
  const active = document.activeElement;
  return active === null || active === document.body ? "nothing" : active.id || active.textContent!;
};

const snapshot = {
  position: { incarnation: "fixture", revision: "1" },
  cursor: "cursor-0",
  rows: {},
  viewer: { Anonymous: { context: null } },
  covers: { keys: [], latestExhausted: [] },
};
const accepted = (clientReqId: string): Response =>
  new Response(
    JSON.stringify({
      update: { Snapshot: { value: snapshot } },
      receipt: {
        transaction: `txn-${clientReqId}`,
        clientReqId,
        patch: {
          baseCursor: "cursor-0",
          cursor: "cursor-0",
          upserts: {},
          deletes: {},
          clientReqIds: [clientReqId],
        },
        effects: [],
      },
    }),
    { status: 200 },
  );
const refused = (field: string): Response =>
  new Response(PageFocusFixture.rejectionJson(field), { status: 422 });

const waiting: { clientReqId: string; answer: (response: Response) => void }[] = [];
let commandCount = 0;
window.fetch = async (request: RequestInfo | URL, init?: RequestInit): Promise<Response> => {
  const url = request instanceof Request ? request.url : String(request);
  const json = (body: unknown): Response => new Response(JSON.stringify(body), { status: 200 });
  if (url.includes("__marcel/i18n")) return json({ locale: "en", catalog: {} });
  if (url.includes("__marcel/db")) {
    return json({ FullSnapshot: { snapshot: { ...snapshot, liveResults: [], histories: [] } } });
  }
  if (!url.includes("__marcel/commands/")) return new Response("", { status: 404 });
  const { command } = JSON.parse(await new Request(request, init).text());
  commandCount += 1;
  return new Promise((answer) => waiting.push({ clientReqId: command.clientReqId, answer }));
};
window.WebSocket = class {
  readyState = 0;
  addEventListener(): void {}
  removeEventListener(): void {}
  close(): void {}
} as unknown as typeof WebSocket;

const sent = () => until("a command", () => waiting.length > 0);
const answer = async (response: (clientReqId: string) => Response): Promise<void> => {
  const command = waiting.shift()!;
  command.answer(response(command.clientReqId));
  await until("the answer", () => document.querySelector("[aria-busy='true']") === null);
  await settled();
};
const press = async (id: string): Promise<void> => {
  element(id).focus();
  element(id).click();
  await settled();
};
const type = (id: string, text: string): void => {
  input(id).focus();
  input(id).select();
  document.execCommand("insertText", false, text);
};
const save = async (): Promise<void> => {
  await press("save");
  await sent();
};

const run = async (): Promise<void> => {
  PageFocusFixture.launch(element("root"));
  await until("the page", () => document.getElementById("open") !== null);

  await press("open");
  type("note", "Lunch");
  type("amount", "2");
  await settled();
  await save();
  check("the button keeps the focus while it saves", focused(), "save");
  check(
    "the button says that it is busy, and the fields are read-only",
    [
      input("save").disabled,
      element("save").getAttribute("aria-disabled"),
      input("amount").disabled,
      input("amount").readOnly,
    ],
    [false, "true", false, true],
  );
  element("save").click();
  await settled();
  check("a second click sends nothing", [commandCount, element("saves").textContent], [1, "1"]);
  await answer(() => refused("amount"));
  check("a refused field gets the focus", focused(), "amount");
  check("and can be edited", input("amount").readOnly, false);

  await save();
  await answer(() => refused(""));
  check("a refusal of the whole form leaves the focus on the button", focused(), "save");

  await save();
  element("search").focus();
  await answer(() => refused("amount"));
  check("a person who moved on keeps their place", focused(), "search");

  input("disabled-while-saving").focus();
  element<HTMLFormElement>("entry-form").requestSubmit();
  await sent();
  await settled();
  await answer(() => refused(""));
  check("a control disabled while saving gets the focus back", focused(), "disabled-while-saving");

  await save();
  await answer(accepted);
  check(
    "a form that closes returns the focus to what opened it",
    [document.getElementById("entry-form"), focused()],
    [null, "open"],
  );

  await press("undo-power");
  await sent();
  check("a row's button keeps the focus while it works", focused(), "undo-power");
  await answer(accepted);
  check("the next row gets the focus", [document.getElementById("power"), focused()], [null, "water"]);

  await press("undo-water");
  await sent();
  await answer(accepted);
  check("the last row passes it to the previous one", focused(), "rent");

  await press("undo-rent");
  await sent();
  await answer(accepted);
  check("an empty list passes it to the title above", focused(), "links-title");
  element("search").focus();
  check("the title leaves no trace", element("links-title").hasAttribute("tabindex"), false);
};

const finish = (status: "passed" | "failed", text: string): void => {
  element("result").textContent = text;
  document.body.dataset.status = status;
};
run().then(
  () => finish("passed", passed.join("\n")),
  (error) => finish("failed", `${error}\nafter:\n${passed.join("\n")}`),
);
