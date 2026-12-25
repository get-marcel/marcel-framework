type NativeControl = HTMLInputElement | HTMLTextAreaElement | HTMLSelectElement;

const REQUIRED = "This field is required";
const FORMAT = "Enter a value in the requested format";

const checkpoints: string[] = [];
const trustedInvalidTargets = new Set<EventTarget>();

document.addEventListener(
  "invalid",
  (event: Event): void => {
    if (event.isTrusted && event.target !== null) {
      trustedInvalidTargets.add(event.target);
    }
  },
  { capture: true },
);

function waitFor<T>(description: string, probe: () => T | null, timeoutMs = 5000): Promise<T> {
  const startedAt = performance.now();
  return new Promise((resolve, reject) => {
    function poll(): void {
      const value = probe();
      if (value !== null) {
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

function check(name: string, condition: boolean): void {
  if (!condition) {
    throw new Error(`Failed checkpoint ${name}`);
  }
  checkpoints.push(name);
}

function element(id: string): HTMLElement {
  const found = document.getElementById(id);
  if (found === null) {
    throw new Error(`Missing #${id}`);
  }
  return found;
}

function controlOrNull(id: string): NativeControl | null {
  const found = document.getElementById(id);
  if (
    found instanceof HTMLInputElement ||
    found instanceof HTMLTextAreaElement ||
    found instanceof HTMLSelectElement
  ) {
    return found;
  }
  return null;
}

function control(id: string): NativeControl {
  const found = controlOrNull(id);
  if (found === null) {
    throw new Error(`Missing native control #${id}`);
  }
  return found;
}

function fixtureState(name: string): string {
  return element("fixture").getAttribute(`data-${name}`) ?? "";
}

function visibleLinkedAlert(target: NativeControl): string | null {
  if (target.getAttribute("aria-invalid") !== "true") {
    return null;
  }
  const describedBy = (target.getAttribute("aria-describedby") ?? "").split(/\s+/);
  for (const id of describedBy) {
    const alert = id === "" ? null : document.getElementById(id);
    const message = alert?.textContent?.trim() ?? "";
    if (
      alert?.getAttribute("role") === "alert" &&
      message !== "" &&
      alert.getClientRects().length > 0
    ) {
      return message;
    }
  }
  return null;
}

function isUnflagged(target: NativeControl): boolean {
  return visibleLinkedAlert(target) === null && !target.hasAttribute("aria-invalid");
}

function when(condition: boolean): true | null {
  return condition ? true : null;
}

function type(target: NativeControl, text: string): void {
  target.value = text;
  target.dispatchEvent(new Event("input", { bubbles: true }));
}

async function saveRejects(
  saveId: string,
  target: NativeControl,
  expected: string,
): Promise<boolean> {
  trustedInvalidTargets.delete(target);
  element(saveId).click();
  const message = await waitFor(`alert for #${target.id}`, () => visibleLinkedAlert(target));
  return trustedInvalidTargets.has(target) && message === expected;
}

async function saveCount(name: string, expected: string): Promise<boolean> {
  await waitFor(`${name} to reach ${expected}`, () => when(fixtureState(name) === expected));
  return fixtureState(name) === expected;
}

async function standaloneRequiredInput(): Promise<void> {
  const first = await waitFor("the name input", () => controlOrNull("name"));
  check("name-save-shows-required", await saveRejects("save-name", first, REQUIRED));
  check("name-save-blocked", fixtureState("name-saves") === "0");
  type(first, "Ana");
  await waitFor("name alert cleared by edit", () => when(isUnflagged(first)));
  check("name-edit-keeps-node", controlOrNull("name") === first && first.value === "Ana");
  element("save-name").click();
  check("name-corrected-saves", await saveCount("name-saves", "1"));
  element("reset-name").click();
  const second = await waitFor("a reset name input", () => {
    const current = controlOrNull("name");
    return current !== first ? current : null;
  });
  check("name-reset-empties", second.value === "");
  check("name-reset-revalidates", await saveRejects("save-name", second, REQUIRED));
  const shownAlertIds = (second.getAttribute("aria-describedby") ?? "")
    .split(/\s+/)
    .filter((id) => document.getElementById(id)?.getAttribute("role") === "alert");
  element("reset-name").click();
  const third = await waitFor("a second reset", () => {
    const current = controlOrNull("name");
    return current !== second ? current : null;
  });
  await waitFor("the old alert removed", () =>
    when(shownAlertIds.every((id) => document.getElementById(id) === null)),
  );
  check("name-reset-removes-alert", shownAlertIds.length > 0 && isUnflagged(third));
}

async function dynamicPattern(): Promise<void> {
  const code = control("code");
  check("code-save-shows-format", await saveRejects("save-code", code, FORMAT));
  element("remove-pattern").click();
  await waitFor("code alert cleared", () =>
    when(!code.hasAttribute("pattern") && isUnflagged(code)),
  );
  check("code-pattern-removal-clears", controlOrNull("code") === code && code.validity.valid);
  element("save-code").click();
  check("code-saves-without-alert", (await saveCount("code-saves", "1")) && isUnflagged(code));
}

async function dynamicRequiredCheckbox(): Promise<void> {
  const consent = control("consent");
  if (!(consent instanceof HTMLInputElement)) {
    throw new Error("#consent is not a checkbox");
  }
  check("consent-save-shows-required", await saveRejects("save-consent", consent, REQUIRED));
  consent.click();
  await waitFor("consent alert cleared by check", () => when(isUnflagged(consent)));
  check("consent-check-clears", consent.checked);
  element("toggle-consent-required").click();
  await waitFor("consent optional", () => when(fixtureState("consent-required") === "false"));
  check("consent-optional-keeps-node", controlOrNull("consent") === consent && !consent.required);
  check("consent-optional-keeps-selection", consent.checked);
  element("toggle-consent-required").click();
  await waitFor("consent required", () => when(fixtureState("consent-required") === "true"));
  check("consent-required-keeps-node", controlOrNull("consent") === consent && consent.required);
  check("consent-required-keeps-selection", consent.checked);
}

function choose(target: NativeControl, value: string): void {
  target.value = value;
  target.dispatchEvent(new Event("change", { bubbles: true }));
}

function linkedAlertIds(target: NativeControl): string[] {
  return (target.getAttribute("aria-describedby") ?? "")
    .split(/\s+/)
    .filter((id) => document.getElementById(id)?.getAttribute("role") === "alert");
}

async function boundPatternWithBlockedSibling(): Promise<void> {
  const code = control("account-code");
  const other = control("account-other");
  check("account-code-save-shows-format", await saveRejects("save-account", code, FORMAT));
  const otherMessage = await waitFor("account other alert", () => visibleLinkedAlert(other));
  check("account-other-save-shows-required", otherMessage === REQUIRED);
  element("remove-account-pattern").click();
  await waitFor("account code alert retired", () =>
    when(!code.hasAttribute("pattern") && isUnflagged(code)),
  );
  check("account-pattern-removal-keeps-sibling", visibleLinkedAlert(other) === REQUIRED);
  trustedInvalidTargets.delete(code);
  check("account-save-still-blocked", await saveRejects("save-account", other, REQUIRED));
  check(
    "account-code-stays-clear",
    !trustedInvalidTargets.has(code) && isUnflagged(code) && controlOrNull("account-code") === code,
  );
  check("account-save-blocked", fixtureState("submitted-account-code") === "");
  type(other, "x");
  element("save-account").click();
  check("account-submits-code", await saveCount("submitted-account-code", "abc"));
}

async function outerFieldsetDisable(): Promise<void> {
  const guest = control("guest");
  check("guest-save-shows-required", await saveRejects("save-guest", guest, REQUIRED));
  element("disable-guest-fieldset").click();
  await waitFor("guest alert cleared by its outer fieldset", () =>
    when(fixtureState("guest-fieldset-disabled") === "true" && isUnflagged(guest)),
  );
  check("guest-fieldset-bars-validation", !guest.willValidate && controlOrNull("guest") === guest);
}

async function requiredRadioGroup(): Promise<void> {
  const basic = control("plan-basic");
  const pro = control("plan-pro");
  if (!(pro instanceof HTMLInputElement)) {
    throw new Error("#plan-pro is not a radio");
  }
  check("plan-save-shows-required", await saveRejects("save-plan", basic, REQUIRED));
  const groupAlerts = element("plan-form").querySelectorAll("[role=alert]");
  check(
    "plan-group-links-one-alert",
    groupAlerts.length === 1 &&
      visibleLinkedAlert(pro) === REQUIRED &&
      linkedAlertIds(basic).join() === groupAlerts[0]?.id &&
      linkedAlertIds(pro).join() === groupAlerts[0]?.id,
  );
  pro.click();
  await waitFor("plan alert cleared by the second option", () =>
    when(isUnflagged(basic) && isUnflagged(pro)),
  );
  check("plan-second-option-selected", pro.checked && fixtureState("plan") === "pro");
  element("save-plan").click();
  check("plan-saves", await saveCount("plan-saves", "1"));
}

async function standaloneRequiredSelect(): Promise<void> {
  const currency = control("currency");
  check("currency-save-shows-required", await saveRejects("save-currency", currency, REQUIRED));
  choose(currency, "USD");
  await waitFor("currency alert cleared by a choice", () =>
    when(fixtureState("currency") === "USD" && isUnflagged(currency)),
  );
  check("currency-choice-keeps-node", controlOrNull("currency") === currency);
  element("save-currency").click();
  check("currency-saves", await saveCount("currency-saves", "1"));
}

async function sanitizedBoundEmail(): Promise<void> {
  const email = control("email");
  check("email-renders-sanitized", email.value === "abc");
  check("email-save-shows-format", await saveRejects("save-email", email, FORMAT));
  check("email-save-blocked", fixtureState("submitted-email") === "");
  type(email, "app@example.com");
  element("save-email").click();
  check("email-submits-correction", await saveCount("submitted-email", "app@example.com"));
}

async function run(): Promise<void> {
  await standaloneRequiredInput();
  await dynamicPattern();
  await dynamicRequiredCheckbox();
  await sanitizedBoundEmail();
  await boundPatternWithBlockedSibling();
  await outerFieldsetDisable();
  await requiredRadioGroup();
  await standaloneRequiredSelect();
  element("result").textContent = checkpoints.join(",");
  document.body.dataset.status = "passed";
}

run().catch((error): void => {
  const reason = error instanceof Error ? (error.stack ?? error.message) : String(error);
  element("result").textContent = `${checkpoints.join(",")} | ${reason}`;
  document.body.dataset.status = "failed";
});
