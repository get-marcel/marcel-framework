declare const PageFocusFixture: {
  launch(root: Element): void;
  rejectionJson(field: string, isOutdatedPage: boolean): string;
  ruleJson(code: string): string;
  outdatedPageJson(): string;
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
const refused = (field: string, isOutdatedPage = false): Response =>
  new Response(PageFocusFixture.rejectionJson(field, isOutdatedPage), { status: 422 });
const refusedByRule = (code: string): Response =>
  new Response(PageFocusFixture.ruleJson(code), { status: 422 });
const entryFields = () =>
  ["note", "amount"].filter((id) => document.getElementById(id) !== null);
const explained = () => {
  const texts = (selector: string) =>
    [...document.querySelectorAll<HTMLElement>(`#entry-form ${selector}`)].filter(
      ({ textContent }) => textContent === "Action rejected.",
    );
  return {
    visible: texts("p").filter((line) => line.getBoundingClientRect().width > 1).length,
    alerts: texts("[role=alert]").map(({ id, dataset }) => id || dataset.slot),
    marked: entryFields().filter((id) => input(id).getAttribute("aria-invalid") === "true"),
    described: entryFields().filter((id) => {
      const description = input(id).getAttribute("aria-describedby");
      return description !== null && element(description).textContent === "Action rejected.";
    }),
  };
};
const outdated = (): Response =>
  new Response(PageFocusFixture.outdatedPageJson(), { status: 422 });
const notices = {
  outdated: "This page was updated. Reload to continue.",
  notSaved: "This could not be saved. Try again later.",
};
const shownNotices = (): string[] =>
  Object.entries(notices)
    .filter(([, text]) =>
      [...document.querySelectorAll("body *")].some(
        ({ children, textContent }) => children.length === 0 && textContent === text,
      ),
    )
    .map(([name]) => name);

const clientErrors: { message: string; stack: string }[] = [];
XMLHttpRequest.prototype.send = (body) => {
  clientErrors.push(JSON.parse(body as string));
};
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
type RealInput = { method: string; params: Record<string, string | number> };
const send = async (...inputs: RealInput[]): Promise<void> => {
  document.body.dataset.input = JSON.stringify(inputs);
  await until("the real input", () => document.body.dataset.input === undefined);
  await settled();
};
const pressKey = (name: string, windowsVirtualKeyCode: number, text: string): Promise<void> => {
  const key = { key: name, code: name, windowsVirtualKeyCode };
  const method = "Input.dispatchKeyEvent";
  return send(
    { method, params: { ...key, type: "keyDown", text } },
    { method, params: { ...key, type: "keyUp" } },
  );
};
const pressEnter = () => pressKey("Enter", 13, "\r");
const pressTab = () => pressKey("Tab", 9, "");
const clickBlankPage = (): Promise<void> => {
  const { clientWidth, clientHeight } = document.documentElement;
  const at = { x: clientWidth - 5, y: clientHeight - 5, button: "left", clickCount: 1 };
  if (document.elementFromPoint(at.x, at.y)?.closest("#root")) throw new Error("no blank page");
  const method = "Input.dispatchMouseEvent";
  return send(
    { method, params: { ...at, type: "mousePressed" } },
    { method, params: { ...at, type: "mouseReleased" } },
  );
};
const press = async (id: string): Promise<void> => {
  element(id).focus();
  await pressEnter();
};
const frame = () => new Promise(requestAnimationFrame);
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
  for (const attempt of ["first", "second"]) {
    await press("save");
    check(`the ${attempt} refusal by the form itself`, [commandCount, focused()], [0, "amount"]);
  }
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
  check("a second click sends nothing", [commandCount, element("saves").textContent], [1, "3"]);
  await press("note");
  check(
    "Enter in a read-only field sends nothing and keeps the focus",
    [commandCount, element("saves").textContent, focused()],
    [1, "3", "note"],
  );
  await answer(() => refused(""));

  await save();
  await answer(() => refused("amount"));
  check("a refused field gets the focus", focused(), "amount");
  check("and can be edited", input("amount").readOnly, false);

  await save();
  await answer(() => refused(""));
  check("a refusal of the whole form leaves the focus on the button", focused(), "save");

  await save();
  await answer(() => refused("unknown"));
  check(
    "a refusal of a field the page does not show says so and keeps what was typed",
    [shownNotices(), input("note").value, input("amount").value],
    [["notSaved"], "Lunch", "2"],
  );
  await save();
  check("which goes away on the next attempt", shownNotices(), []);
  await answer(outdated);
  check(
    "an outdated page asks to reload and keeps what was typed",
    [shownNotices(), input("note").value, input("amount").value],
    [["outdated"], "Lunch", "2"],
  );
  await save();
  await answer(() => refused("unknown", true));
  check(
    "an outdated page refused for a field it does not show asks to reload too",
    shownNotices(),
    ["outdated"],
  );

  await save();
  await answer(() => refusedByRule("BLOCKED"));
  const blocked = {
    visible: 1,
    alerts: ["amount-error"],
    marked: ["note", "amount"],
    described: ["note", "amount"],
  };
  check("a rule marks two fields and says its message once", explained(), blocked);
  check("and the first marked field of the page gets the focus", focused(), "note");
  await press("preview");
  check("the message goes to the foot of the form while its fields are hidden", explained(), {
    visible: 1,
    alerts: ["form-errors"],
    marked: [],
    described: [],
  });
  await press("preview");
  check("and returns to them when they show again", explained(), blocked);
  type("amount", "3");
  await settled();
  check("an edit of one field answers the whole refusal", explained(), {
    visible: 0,
    alerts: [],
    marked: [],
    described: [],
  });
  const sentBefore = commandCount;
  type("note", "Local");
  await press("save");
  check("the preview shows the same rule the same way", explained(), blocked);
  check("without sending the command", commandCount, sentBefore);
  type("note", "Lunch");
  type("amount", "2");
  await save();
  await answer(() => refusedByRule("REASON_MISSING"));
  check("a message whose first field is not on the page moves to the next", explained(), {
    visible: 1,
    alerts: ["note-error"],
    marked: ["note"],
    described: ["note"],
  });
  await save();
  await answer(() => refusedByRule("REASON_HIDDEN"));
  check(
    "and to the foot of the form when the page shows none of its fields",
    [explained(), shownNotices()],
    [{ visible: 1, alerts: ["form-errors"], marked: [], described: [] }, []],
  );

  await save();
  await answer(() => refusedByRule("BROKEN"));
  check("a command that throws shows the refusal as it came", explained(), {
    visible: 1,
    alerts: ["form-errors"],
    marked: [],
    described: [],
  });
  const reported = clientErrors.at(-1)!;
  check(
    "and the server hears of it, with the place that threw",
    [reported.message, reported.stack.includes("whenRejectedShows")],
    ["SaveEntryCommand.whenRejectedShows threw: IllegalStateException: broken", true],
  );

  await save();
  element("search").focus();
  await answer(() => refused("amount"));
  check("a person who moved on keeps their place", focused(), "search");

  await save();
  await clickBlankPage();
  check("a click on blank page lets the focus go", focused(), "nothing");
  await answer(() => refused("amount"));
  check("and a refusal does not take it back", focused(), "nothing");

  await save();
  const svg = document.createElementNS("http://www.w3.org/2000/svg", "svg");
  svg.id = "drawing";
  svg.setAttribute("tabindex", "0");
  document.body.append(svg);
  svg.focus();
  await answer(() => refused("amount"));
  check("nor from a focused drawing", focused(), "drawing");

  input("save").focus();
  element<HTMLFormElement>("entry-form").addEventListener(
    "submit",
    (event) => {
      event.preventDefault();
      event.stopImmediatePropagation();
    },
    { capture: true, once: true },
  );
  element("save").click();
  await settled();
  check("an earlier error waits for the app to answer", focused(), "save");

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

  await press("open");
  element("search").focus();
  input("note").focus();
  await press("cancel");
  check("also when another control was used before entering it", focused(), "open");

  type("tag", "food");
  await settled();
  await pressEnter();
  await sent();
  check("a field that empties itself keeps the focus", [focused(), input("tag").value], ["tag", ""]);
  await answer(() => refused("tag"));
  check("and after a refusal", [focused(), input("tag").value], ["tag", "food"]);
  await pressEnter();
  await sent();
  await answer(accepted);
  check("and once accepted", [focused(), input("tag").value], ["tag", ""]);

  type("limit", "5");
  await settled();
  await pressEnter();
  await sent();
  await pressEnter();
  await pressTab();
  check(
    "Enter and Tab in a field being saved show no error",
    [focused(), document.querySelectorAll("[aria-invalid='true']").length],
    ["set-limit", 0],
  );
  await answer(accepted);
  check("a form that was always there passes it to its replacement", focused(), "limit-set");

  type("tag", "home");
  await settled();
  await press("add-tag");
  await sent();
  await answer(accepted);
  input("tag").setAttribute("aria-invalid", "true");
  await settled();
  check("a later error does not take the focus", focused(), "add-tag");
  input("tag").removeAttribute("aria-invalid");

  element("search").focus();
  element("search").blur();
  input("open").disabled = true;
  await settled();
  input("open").disabled = false;
  await settled();
  check("an unrelated change does not bring the focus back", focused(), "nothing");

  const resend = document.createElement("button");
  resend.id = "resend";
  document.body.append(resend);
  resend.focus();
  resend.disabled = true;
  await settled();
  resend.disabled = false;
  await settled();
  check("nor does a control disabled outside a submission", focused(), "nothing");
  resend.remove();

  await press("approve-rent");
  check("a button replaced by text leaves the focus on its row", focused(), "rent");
  await pressTab();
  check("and Tab goes on in the row", focused(), "undo-rent");

  await press("more-rent");
  await pressTab();
  check("Tab enters the popover", focused(), "mute-rent");
  await pressEnter();
  check("a popover that closes returns the focus to its button", focused(), "more-rent");
  await pressTab();
  check("and Tab goes on after it", focused(), "approve-power");

  const toolbar = document.createElement("div");
  toolbar.innerHTML = "<button id='archive'></button><button id='publish'></button>";
  document.body.append(toolbar);
  element("publish").focus();
  element("publish").remove();
  await settled();
  check("a lone button passes the focus to the one beside it", focused(), "archive");
  const published = document.createElement("span");
  published.id = "published";
  element("archive").before(published);
  element("archive").remove();
  await settled();
  check("and to what replaces it", focused(), "published");
  toolbar.remove();
  await settled();

  await press("delete-phone");
  await press("confirm-delete");
  await sent();
  await answer(accepted);
  check(
    "a row deleted in a dialog passes the focus to the next row",
    [document.getElementById("phone"), focused()],
    [null, "rent"],
  );

  await press("close");
  check("content that replaces the button gets the focus", focused(), "closed");
  element("closed").dispatchEvent(new FocusEvent("blur"));
  check("and keeps it while the window is away", element("closed").getAttribute("tabindex"), "-1");

  const list = document.createElement("ul");
  list.innerHTML = "<li><button id='first'></button></li><li></li><li id='third'></li>";
  document.body.append(list);
  element("first").focus();
  list.firstElementChild!.remove();
  await frame();
  list.firstElementChild!.remove();
  await settled();
  check("two rows gone in a row pass it to the third", focused(), "third");

  list.innerHTML =
    "<li id='before'></li><li><button id='gone'></button></li><li></li><li id='after'></li>";
  element("gone").focus();
  const [, row, neighbour] = list.children;
  row.remove();
  neighbour.remove();
  await settled();
  check("two rows gone at once pass it to the next one left", focused(), "after");

  list.innerHTML = "<li id='before'></li><li></li><li><button id='gone'></button></li>";
  element("gone").focus();
  list.lastElementChild!.remove();
  list.lastElementChild!.remove();
  await settled();
  check("or to the previous one", focused(), "before");
  list.remove();
  await settled();

  const section = document.createElement("div");
  section.innerHTML =
    "<h3 id='own'></h3><button id='send'></button><p id='hint'></p><h3 id='below'></h3>";
  document.body.append(section);
  element("send").focus();
  element("send").remove();
  element("hint").remove();
  await settled();
  check("a button gone with its hint passes it to its own title", focused(), "own");

  section.innerHTML = "<button id='send'></button><button id='beside'></button>";
  element("send").focus();
  element("send").outerHTML = "<button id='send' hidden></button>";
  await settled();
  check("a redrawn button that cannot take it passes it on", focused(), "beside");
  section.remove();
  await settled();

  await press("undo-power");
  await sent();
  await answer(outdated);
  check("a button of an outdated page asks to reload too", shownNotices(), ["outdated"]);

  await press("undo-power");
  await sent();
  await answer(() => refused("link"));
  check("a button refused for a field says so", shownNotices(), ["notSaved"]);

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

  await press("open");
  input("note").focus();
  location.hash = "again";
  await until("the new page", () => document.getElementById("entry-form") === null);
  await settled();
  check("a new page starts with no focus", focused(), "nothing");

  location.hash = "same";
  await settled();
  await press("close");
  check("a page that draws nothing new does not stop the next recovery", focused(), "closed");
};

const finish = (status: "passed" | "failed", text: string): void => {
  element("result").textContent = text;
  document.body.dataset.status = status;
};
run().then(
  () => finish("passed", passed.join("\n")),
  (error) => finish("failed", `${error}\nafter:\n${passed.join("\n")}`),
);
