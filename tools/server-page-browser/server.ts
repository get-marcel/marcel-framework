declare const ServerPageFixture: {
  rowsJson(): string;
  liveResultsJson(): string;
};

const gate = (): { opened: Promise<void>; open: () => void } => {
  const { promise, resolve } = Promise.withResolvers<void>();
  return { opened: promise, open: resolve };
};
const gates = { rows: gate(), dish: gate() };
const rows = JSON.parse(ServerPageFixture.rowsJson());
const liveResults: { key: unknown }[] = JSON.parse(ServerPageFixture.liveResultsJson());

window.fetch = async (input: RequestInfo | URL, init?: RequestInit): Promise<Response> => {
  const url = input instanceof Request ? input.url : String(input);
  const answer = (body: unknown): Response => new Response(JSON.stringify(body), { status: 200 });
  if (url.includes("__marcel/i18n")) return answer({ locale: "en", catalog: {} });
  if (!url.includes("__marcel/db")) return new Response("", { status: 404 });
  const { covers, watchedKeys } = JSON.parse(await new Request(input, init).text());
  await (covers.length === 0 ? gates.rows : gates.dish).opened;
  const snapshot = {
    position: { incarnation: "fixture", revision: String(1 + covers.length) },
    cursor: "cursor-0",
    rows: covers.length === 0 ? {} : rows,
    viewer: { Anonymous: { context: null } },
    covers: { keys: covers, latestExhausted: [] },
    liveResults: liveResults.filter(({ key }) =>
      watchedKeys.some((watched: unknown) => JSON.stringify(watched) === JSON.stringify(key)),
    ),
    histories: [],
  };
  return answer({ FullSnapshot: { snapshot } });
};
window.WebSocket = class {
  readyState = 0;
  addEventListener(): void {}
  removeEventListener(): void {}
  close(): void {}
} as unknown as typeof WebSocket;

document.write(sessionStorage.getItem("server-page") ?? "");
