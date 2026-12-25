import { createServer, type ServerResponse } from "node:http";
import { readFile } from "node:fs/promises";
import { resolve, extname, sep } from "node:path";

const outputDirectory = process.argv[2];
const port = Number(process.argv[3]);
if (!outputDirectory || !Number.isInteger(port) || port < 1 || port > 65535) {
  throw new Error("Expected the fixture output directory and a valid port");
}
const root = resolve(outputDirectory);
const position = { incarnation: "page-model-browser", revision: "1" };
const covers = { keys: [], latestExhausted: [] };
const snapshot = {
  position,
  cursor: "cursor-0",
  rows: {},
  viewer: { Anonymous: { context: null } },
  covers,
};

type Json = null | boolean | number | string | readonly Json[] | { readonly [key: string]: Json };

function isJsonString(value: unknown): value is string {
  return Object.prototype.toString.call(value) === "[object String]";
}

function sendJson(response: ServerResponse, status: number, value: Json): void {
  response.writeHead(status, { "Content-Type": "application/json" });
  response.end(JSON.stringify(value));
}

let bootstrapGate = Promise.withResolvers<void>();

const server = createServer(async (request, response) => {
  const path = new URL(request.url ?? "/", "http://127.0.0.1").pathname;
  if (request.method === "POST" && path === "/__marcel/db") {
    await bootstrapGate.promise;
    sendJson(response, 200, {
      FullSnapshot: { snapshot: { ...snapshot, liveResults: [], histories: [] } },
    });
  } else if (request.method === "POST" && path === "/__fixture/release-bootstrap") {
    bootstrapGate.resolve();
    response.writeHead(204).end();
  } else if (request.method === "GET" && path === "/__marcel/i18n") {
    sendJson(response, 200, { locale: "en", catalog: {} });
  } else if (request.method === "GET" && path === "/__marcel/ws/commits") {
    sendJson(response, 404, { error: "fixture websocket intentionally unavailable" });
  } else if (request.method === "POST" && path === "/__marcel/commands/CreateRoomCommand") {
    const chunks: Buffer[] = [];
    for await (const chunk of request) chunks.push(Buffer.from(chunk));
    const body: unknown = JSON.parse(Buffer.concat(chunks).toString("utf8"));
    const command = body instanceof Object && "command" in body ? body.command : null;
    const clientReqId = command instanceof Object && "clientReqId" in command
      ? command.clientReqId
      : null;
    if (!isJsonString(clientReqId)) {
      sendJson(response, 400, { error: "Expected clientReqId" });
      return;
    }
    sendJson(response, 200, {
      update: { Snapshot: { value: snapshot } },
      receipt: {
        transaction: "txn-created",
        clientReqId: clientReqId,
        patch: {
          baseCursor: "cursor-0", cursor: "cursor-0", upserts: {}, deletes: {},
          clientReqIds: [clientReqId],
        },
        effects: [],
      },
    });
  } else if (request.method === "POST" && path === "/__marcel/client-error") {
    response.writeHead(204).end();
  } else if (request.method === "GET") {
    if (request.headers["sec-fetch-dest"] === "document") {
      bootstrapGate = Promise.withResolvers<void>();
    }
    const candidate = resolve(root, `.${decodeURIComponent(path)}`);
    if (!candidate.startsWith(root + sep) && candidate !== root) {
      response.writeHead(403).end();
      return;
    }
    const file = await readFile(candidate).catch(() => null);
    const content = file ?? await readFile(resolve(root, "index.html"));
    const contentType = file && extname(candidate) === ".js" ? "text/javascript" : "text/html";
    response.writeHead(200, { "Content-Type": contentType });
    response.end(content);
  } else {
    sendJson(response, 404, { error: `unexpected ${request.method} ${path}` });
  }
});
server.listen(port, "127.0.0.1");
