// Stands in for the app's server. Each gate holds its answers until it opens.
const gate = () => {
  const { promise, resolve } = Promise.withResolvers();
  return { opened: promise, open: resolve };
};
const gates = { rows: gate(), dish: gate() };
const rows = JSON.parse(ServerPageFixture.rowsJson());

window.fetch = async (input, init) => {
  const url = String(input.url ?? input);
  const answer = (body) => new Response(JSON.stringify(body), { status: 200 });
  if (url.includes("__marcel/i18n")) return answer({ locale: "en", catalog: {} });
  if (!url.includes("__marcel/db")) return new Response("", { status: 404 });
  const { covers } = JSON.parse(await new Request(input, init).text());
  await (covers.length === 0 ? gates.rows : gates.dish).opened;
  const snapshot = {
    position: { incarnation: "fixture", revision: String(1 + covers.length) },
    cursor: "cursor-0",
    rows: covers.length === 0 ? {} : rows,
    viewer: { Anonymous: { context: null } },
    covers: { keys: covers, latestExhausted: [] },
    liveResults: [],
    histories: [],
  };
  return answer({ FullSnapshot: { snapshot } });
};
window.WebSocket = class {
  readyState = 0;
  addEventListener() {}
  removeEventListener() {}
  close() {}
};

document.write(sessionStorage.getItem("server-page"));
