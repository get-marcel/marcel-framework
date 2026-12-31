import { type ChildProcess, spawn } from "node:child_process";
import { once } from "node:events";
import { createWriteStream } from "node:fs";
import { mkdtemp, readFile, writeFile } from "node:fs/promises";
import { join } from "node:path";
import { setTimeout as sleep } from "node:timers/promises";
import { pathToFileURL } from "node:url";

type FixtureOutcome =
  | { readonly kind: "finished"; readonly status: "passed" | "failed"; readonly result: string }
  | { readonly kind: "timedOut"; readonly waitingFor: string; readonly result: string };

type Deadline = number & { readonly __brand: "Deadline" };

type RuntimeEvaluation = { readonly expression: string; readonly awaitPromise?: boolean; readonly returnByValue?: boolean };
type RequestedInput = {
  readonly method: "Input.dispatchKeyEvent" | "Input.dispatchMouseEvent";
  readonly params: Readonly<Record<string, string | number>>;
};
type DevToolsParams = RuntimeEvaluation | { readonly url: string } | { readonly enabled: boolean } | RequestedInput["params"] | Readonly<Record<never, never>>;

type DevToolsResponse = {
  readonly id: number;
  readonly result?: {
    readonly result?: { readonly value?: string };
  };
};

type DevTools = {
  readonly send: (method: string, params: DevToolsParams, deadline: Deadline) => Promise<DevToolsResponse>;
  readonly close: () => void;
};

type PendingRequest = {
  readonly resolve: (response: DevToolsResponse) => void;
  readonly reject: (reason: Error) => void;
};

const FIXTURE_TIMEOUT_MS = 30_000;
const SNAPSHOT_TIMEOUT_MS = 5_000;
const STOP_TIMEOUT_MS = 5_000;
const CHECK_TIMEOUT_MS = 1_000;
const POLL_INTERVAL_MS = 100;
const NEVER_SETTLES = "new Promise(() => {})";

class DeadlineExceeded extends Error {
  readonly waitingFor: string;

  constructor(waitingFor: string) {
    super(`Timed out waiting for ${waitingFor}`);
    this.waitingFor = waitingFor;
  }
}

function deadlineAfter(timeoutMs: number): Deadline {
  return (performance.now() + timeoutMs) as Deadline;
}

function remainingMs(deadline: Deadline): number {
  return Math.max(0, Math.ceil(deadline - performance.now()));
}

function beforeDeadline<T>(deadline: Deadline, waitingFor: string, work: Promise<T>): Promise<T> {
  const remaining = remainingMs(deadline);
  if (remaining === 0) {
    return Promise.race([Promise.reject(new DeadlineExceeded(waitingFor)), work]);
  }
  return new Promise((resolve, reject) => {
    const timer = setTimeout(() => reject(new DeadlineExceeded(waitingFor)), remaining);
    work.then(
      (value) => {
        clearTimeout(timer);
        resolve(value);
      },
      (reason) => {
        clearTimeout(timer);
        reject(reason);
      },
    );
  });
}

function isJsonString(value: unknown): value is string {
  return Object.prototype.toString.call(value) === "[object String]";
}

function decodeResponse(json: string): DevToolsResponse | null {
  const payload: unknown = JSON.parse(json);
  if (!(payload instanceof Object) || !("id" in payload) ||
      !Number.isSafeInteger(payload.id)) return null;
  const id = Number(payload.id);
  const result = "result" in payload ? payload.result : null;
  const remoteObject = result instanceof Object && "result" in result ? result.result : null;
  const value = remoteObject instanceof Object && "value" in remoteObject ? remoteObject.value : null;
  return isJsonString(value)
    ? { id, result: { result: { value } } }
    : { id };
}

async function readDevToolsPort$(profileDir: string, deadline: Deadline): Promise<string> {
  while (performance.now() < deadline) {
    try {
      const [port] = (await readFile(join(profileDir, "DevToolsActivePort"), "utf8")).split("\n");
      if (port !== undefined && port !== "") {
        const number = Number(port);
        if (Number.isInteger(number) && number > 0 && number < 65_536) {
          return String(number);
        }
      }
    } catch {
      // Chrome writes the file once its endpoint listens.
    }
    await sleep(POLL_INTERVAL_MS);
  }
  throw new DeadlineExceeded("Chrome's DevTools port");
}

async function fetchPageSocketUrl$(port: string, deadline: Deadline): Promise<string> {
  let targets: unknown;
  try {
    const response = await fetch(`http://127.0.0.1:${port}/json/list`, {
      signal: AbortSignal.timeout(remainingMs(deadline)),
    });
    if (!response.ok) {
      throw new Error(`Chrome's page target request failed with HTTP ${response.status}`);
    }
    targets = await response.json();
  } catch (error) {
    if (error instanceof DOMException && error.name === "TimeoutError") {
      throw new DeadlineExceeded("Chrome's page targets");
    }
    throw error;
  }
  const pages = Array.isArray(targets) ? targets : [];
  for (const target of pages) {
    if (!(target instanceof Object) || !("type" in target) || target.type !== "page" ||
        !("webSocketDebuggerUrl" in target)) continue;
    const url = target.webSocketDebuggerUrl;
    if (isJsonString(url)) {
      const endpoint = new URL(url);
      if (
        endpoint.protocol === "ws:" &&
        endpoint.hostname === "127.0.0.1" &&
        endpoint.port === port
      ) {
        return endpoint.href;
      }
    }
  }
  throw new Error("Chrome exposed no page target");
}

async function connect$(url: string, deadline: Deadline): Promise<DevTools> {
  const socket = new WebSocket(url);
  const pending = new Map<number, PendingRequest>();
  let closedReason: Error | null = null;
  function failPending(reason: Error): void {
    closedReason ??= reason;
    for (const request of pending.values()) {
      request.reject(closedReason);
    }
    pending.clear();
  }
  socket.addEventListener("error", () => failPending(new Error("DevTools connection failed")));
  socket.addEventListener("close", () => failPending(new Error("DevTools connection closed")));
  socket.addEventListener("message", (event: MessageEvent): void => {
    const response = decodeResponse(String(event.data));
    if (response === null) return;
    const request = pending.get(response.id);
    if (request !== undefined) {
      pending.delete(response.id);
      request.resolve(response);
    }
  });
  const opened = new Promise<void>((resolve, reject) => {
    socket.addEventListener("open", () => resolve(), { once: true });
    const rejectConnection = (): void => reject(closedReason);
    socket.addEventListener("error", rejectConnection, { once: true });
    socket.addEventListener("close", rejectConnection, { once: true });
  });
  try {
    await beforeDeadline(deadline, "the DevTools connection", opened);
  } catch (error) {
    socket.close();
    throw error;
  }
  let nextId = 0;
  return {
    send: (method: string, params: DevToolsParams, requestDeadline: Deadline): Promise<DevToolsResponse> => {
      if (closedReason !== null) {
        return Promise.reject(closedReason);
      }
      if (remainingMs(requestDeadline) === 0) {
        return Promise.reject(new DeadlineExceeded(method));
      }
      nextId += 1;
      const id = nextId;
      const response = new Promise<DevToolsResponse>((resolve, reject) => {
        pending.set(id, { resolve, reject });
      });
      socket.send(JSON.stringify({ id, method, params }));
      return beforeDeadline(requestDeadline, method, response).finally(() => pending.delete(id));
    },
    close: (): void => {
      failPending(new Error("DevTools connection closed"));
      socket.close();
    },
  };
}

async function evaluate$(
  devTools: DevTools,
  expression: string,
  deadline: Deadline,
): Promise<string> {
  const response = await devTools.send(
    "Runtime.evaluate",
    { expression, returnByValue: true },
    deadline,
  );
  return response.result?.result?.value ?? "";
}

// A fixture asks for real keys and clicks through `data-input` on its body.
async function sendRequestedInput$(devTools: DevTools, deadline: Deadline): Promise<void> {
  const requested = await evaluate$(devTools, "document.body?.dataset.input ?? ''", deadline);
  if (requested === "") return;
  for (const { method, params } of JSON.parse(requested) as readonly RequestedInput[]) {
    await devTools.send(method, params, deadline);
  }
  await evaluate$(devTools, "delete document.body.dataset.input; ''", deadline);
}

async function stopChrome$(chrome: ChildProcess): Promise<void> {
  if (chrome.pid === undefined || chrome.exitCode !== null || chrome.signalCode !== null) {
    return;
  }
  const exited = once(chrome, "exit");
  chrome.kill();
  const hasStopped = await Promise.race([
    exited.then(() => true),
    sleep(STOP_TIMEOUT_MS, false, { ref: false }),
  ]);
  if (!hasStopped) {
    chrome.kill("SIGKILL");
    await exited;
  }
}

async function withChrome$<T>(
  chromePath: string,
  outputDir: string,
  deadline: Deadline,
  use: (devTools: DevTools, chrome: ChildProcess) => Promise<T>,
): Promise<T> {
  const profileDir = await mkdtemp(join(outputDir, "chrome-profile-"));
  const log = createWriteStream(join(outputDir, "chrome.log"));
  const chrome = spawn(
    chromePath,
    [
      "--headless=new",
      "--disable-gpu",
      "--disable-background-networking",
      "--disable-component-update",
      "--remote-debugging-address=127.0.0.1",
      "--remote-debugging-port=0",
      `--user-data-dir=${profileDir}`,
      "about:blank",
    ],
    { stdio: ["ignore", "pipe", "pipe"] },
  );
  chrome.stdout.pipe(log, { end: false });
  chrome.stderr.pipe(log, { end: false });
  let devTools: DevTools | null = null;
  try {
    await beforeDeadline(deadline, "Chrome to start", once(chrome, "spawn"));
    const port = await readDevToolsPort$(profileDir, deadline);
    devTools = await connect$(await fetchPageSocketUrl$(port, deadline), deadline);
    return await use(devTools, chrome);
  } finally {
    devTools?.close();
    await stopChrome$(chrome);
    log.end();
  }
}

async function pollFixture$(
  devTools: DevTools,
  outputDir: string,
  deadline: Deadline,
): Promise<FixtureOutcome> {
  let result = "";
  try {
    await devTools.send("Runtime.enable", {}, deadline);
    // A headless page without the window focus fires no focus events.
    await devTools.send("Emulation.setFocusEmulationEnabled", { enabled: true }, deadline);
    const url = pathToFileURL(join(outputDir, "index.html")).href;
    await devTools.send("Page.navigate", { url }, deadline);
    while (performance.now() < deadline) {
      await sleep(POLL_INTERVAL_MS);
      await sendRequestedInput$(devTools, deadline);
      const status = await evaluate$(devTools, "document.body?.dataset.status ?? ''", deadline);
      result = await evaluate$(
        devTools,
        "document.getElementById('result')?.textContent ?? ''",
        deadline,
      );
      if (status === "passed" || status === "failed") {
        return { kind: "finished", status, result };
      }
    }
    throw new DeadlineExceeded("the fixture to finish");
  } catch (error) {
    if (error instanceof DeadlineExceeded) {
      return { kind: "timedOut", waitingFor: error.waitingFor, result };
    }
    throw error;
  }
}

async function runFixture$(chromePath: string, outputDir: string): Promise<FixtureOutcome> {
  const deadline = deadlineAfter(FIXTURE_TIMEOUT_MS);
  try {
    return await withChrome$(chromePath, outputDir, deadline, async (devTools) => {
      const outcome = await pollFixture$(devTools, outputDir, deadline);
      try {
        const html = await evaluate$(
          devTools,
          "document.documentElement.outerHTML",
          deadlineAfter(SNAPSHOT_TIMEOUT_MS),
        );
        await writeFile(join(outputDir, "dom.html"), html);
      } catch (error) {
        const reason = error instanceof Error ? error.message : String(error);
        process.stderr.write(`Rendered DOM not saved: ${reason}\n`);
      }
      return outcome;
    });
  } catch (error) {
    if (error instanceof DeadlineExceeded) {
      return { kind: "timedOut", waitingFor: error.waitingFor, result: "" };
    }
    throw error;
  }
}

function failureOf(request: Promise<DevToolsResponse>): Promise<Error | null> {
  return request.then(
    () => null,
    (reason) => reason instanceof Error ? reason : new Error(String(reason)),
  );
}

async function checkCleanup$(chromePath: string, outputDir: string): Promise<void> {
  const deadline = deadlineAfter(FIXTURE_TIMEOUT_MS);
  const chrome = await withChrome$(chromePath, outputDir, deadline, async (devTools, owned) => {
    const neverSettles = { expression: NEVER_SETTLES, awaitPromise: true };
    const startedAt = performance.now();
    const stalled = await failureOf(
      devTools.send("Runtime.evaluate", neverSettles, deadlineAfter(CHECK_TIMEOUT_MS)),
    );
    const elapsedMs = performance.now() - startedAt;
    if (!(stalled instanceof DeadlineExceeded) || elapsedMs > 2 * CHECK_TIMEOUT_MS) {
      throw new Error(`A stalled request did not time out: ${String(stalled)}`);
    }
    const pending = failureOf(devTools.send("Runtime.evaluate", neverSettles, deadline));
    devTools.close();
    const closed = await beforeDeadline(deadlineAfter(CHECK_TIMEOUT_MS), "a closed request", pending);
    if (!(closed instanceof Error) || closed instanceof DeadlineExceeded) {
      throw new Error(`Closing did not reject a pending request: ${String(closed)}`);
    }
    return owned;
  });
  if (chrome.exitCode === null && chrome.signalCode === null) {
    throw new Error("The owned Chrome is still running");
  }
  process.stdout.write("cleanup check passed\n");
}

const [mode, chromePath, outputDir] = process.argv.slice(2);
if (
  (mode !== "--fixture" && mode !== "--check-cleanup") ||
  chromePath === undefined ||
  outputDir === undefined
) {
  throw new Error("Usage: chrome.ts --fixture|--check-cleanup <chrome-executable> <output-dir>");
}
if (mode === "--check-cleanup") {
  await checkCleanup$(chromePath, outputDir);
} else {
  const outcome = await runFixture$(chromePath, outputDir);
  switch (outcome.kind) {
    case "finished":
      process.stdout.write(`${outcome.status}: ${outcome.result}\n`);
      process.exitCode = outcome.status === "passed" ? 0 : 1;
      break;
    case "timedOut":
      process.stderr.write(
        `Fixture timed out waiting for ${outcome.waitingFor} after: ${outcome.result}\n`,
      );
      process.exitCode = 1;
      break;
    default: {
      const _exhaustive: never = outcome;
      throw new Error(`Unknown outcome ${String(_exhaustive)}`);
    }
  }
}
