const targetPath = "/rooms/room-created/player-created";
const phaseKey = "page-model-fixture-phase";
const reloadCountKey = "page-model-fixture-reloads";

function waitFor(description, predicate, timeoutMs = 10000) {
  const startedAt = performance.now();
  return new Promise((resolve, reject) => {
    function poll() {
      const value = predicate();
      if (value) {
        resolve(value);
      } else if (performance.now() - startedAt >= timeoutMs) {
        reject(new Error(`Timed out waiting for ${description}`));
      } else {
        window.setTimeout(poll, 25);
      }
    }
    poll();
  });
}

function attribute(element, name) {
  return element.getAttribute(name) ?? "";
}

function shellContext(shell) {
  return [
    `page=${attribute(shell, "data-page")}`,
    `epoch=${attribute(shell, "data-page-epoch")}`,
    `snapshot=${attribute(shell, "data-snapshot-arrived")}`,
    `auth=${attribute(shell, "data-auth")}`,
    `pendingRoute=${attribute(shell, "data-pending-route")}`,
    `entered=${attribute(shell, "data-entered-pages")}`,
  ].join(";");
}

function roomContext(room, shell) {
  return [
    `room=${attribute(room, "data-room")}`,
    `player=${attribute(room, "data-player")}`,
    `label=${attribute(room, "data-label")}`,
    shellContext(shell),
  ].join(";");
}

function fail(error) {
  document.querySelector("#result").textContent = String(error?.stack ?? error);
  document.body.dataset.status = "failed";
}

async function runInitialBoot() {
  if (window.location.pathname !== "/") {
    throw new Error(`Initial boot started at unexpected URL ${window.location.href}`);
  }
  if (window.sessionStorage.getItem(reloadCountKey) !== null) {
    throw new Error("Initial boot found an existing reload count");
  }

  await fetch("/__fixture/release-bootstrap", { method: "POST" });
  const createButton = await waitFor("the Home page after startup", () =>
    document.querySelector("#create-room")
  );
  createButton.click();

  const room = await waitFor("confirmation-driven room navigation", () => {
    const roomElement = document.querySelector("#room-context");
    return roomElement && window.location.pathname === targetPath ? roomElement : null;
  });
  const shell = document.querySelector("#shell-state");
  window.sessionStorage.setItem("created-context", roomContext(room, shell));
  window.sessionStorage.setItem("created-url", window.location.href);
  window.sessionStorage.setItem(phaseKey, "reload");
  window.sessionStorage.setItem(reloadCountKey, "1");
  window.localStorage.setItem("marcel-uid", "fixture-user");
  window.location.reload();
}

async function runReloadedBoot() {
  if (window.sessionStorage.getItem(reloadCountKey) !== "1") {
    throw new Error("Reloaded boot exceeded or missed the single allowed reload");
  }
  if (window.location.pathname !== targetPath) {
    throw new Error(`Reloaded boot lost the room URL: ${window.location.href}`);
  }

  const gatedShell = await waitFor("the real startup route/auth/snapshot gate", () => {
    const shell = document.querySelector("#shell-state");
    return shell &&
      attribute(shell, "data-pending-route") === targetPath.slice(1) &&
      attribute(shell, "data-snapshot-arrived") === "false" &&
      attribute(shell, "data-auth") === "Validating"
      ? shell
      : null;
  });
  const startupContext = shellContext(gatedShell);
  await fetch("/__fixture/release-bootstrap", { method: "POST" });

  const room = await waitFor("the restored Room page after startup", () => {
    const roomElement = document.querySelector("#room-context");
    const shell = document.querySelector("#shell-state");
    return roomElement &&
      shell &&
      attribute(shell, "data-snapshot-arrived") === "true" &&
      attribute(shell, "data-auth") === "Anonymous" &&
      attribute(shell, "data-pending-route") === "" &&
      attribute(shell, "data-entered-pages") === "Room"
      ? roomElement
      : null;
  });
  const restoredShell = document.querySelector("#shell-state");
  const result = [
    `created=${window.sessionStorage.getItem("created-context")}`,
    `url=${window.sessionStorage.getItem("created-url")}`,
    `startup=${startupContext}`,
    `restored=${roomContext(room, restoredShell)}`,
    `reloads=${window.sessionStorage.getItem(reloadCountKey)}`,
  ].join("|");
  document.querySelector("#result").textContent = result;
  document.body.dataset.status = "passed";
}

const phase = window.sessionStorage.getItem(phaseKey);
const run = phase === null ? runInitialBoot : phase === "reload" ? runReloadedBoot : null;
if (run === null) {
  fail(new Error(`Unknown fixture phase ${phase}`));
} else {
  run().catch(fail);
}
