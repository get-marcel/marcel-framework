# Native input feedback browser check

Rerun `tools/native-input-feedback-browser/run.sh` after changing how native
input controls report browser validation, such as the feedback wrapper,
`FormUi` bound text editors, Select, Checkbox or RadioGroupItem.

The script packages this worktree's framework with a small Tyrian page, strips
the types from `driver.ts` with Node's built-in `stripTypeScriptTypes`, and
runs `chrome.ts`. That helper starts headless Chrome with its own profile and a
loopback DevTools endpoint, opens the page from a file URL with no server, and
polls the page's status in real time so Tyrian can render on animation frames.
Connecting and polling share a 30-second deadline. Timeouts name the step that
stalled. Saving the rendered DOM and shutting down Chrome each get five
additional seconds.

The driver submits each form by clicking Save and requires Chrome's own trusted
`invalid` event and a visible linked alert. It checks a required standalone
input, a pattern that disappears, a checkbox whose `required` changes, a bound
Email whose stored text Chrome displays trimmed, a bound pattern that
disappears while a required sibling still blocks Save, a standalone input whose
outer fieldset becomes disabled, a required radio group with one alert cleared
by its second option, and a required standalone Select corrected by a choice.
Edits are scripted `input` and `change` events; the check prints the passed
checkpoints.

A second `chrome.ts --check-cleanup` run then confirms that a DevTools request
Chrome never answers fails at its deadline, closing the connection rejects a
pending request, and the started Chrome exits.

Set `CHROME_BIN` if Chrome is not installed at the platform's standard path.
Set `NATIVE_FEEDBACK_BROWSER_OUTPUT_DIR` to an empty task-owned directory to
retain the bundle, the rendered DOM and Chrome's logs. Otherwise the invocation
removes its temporary directory. Requires Node.js 22.13 or later, for
`module.stripTypeScriptTypes`, `--experimental-strip-types` and the built-in
`WebSocket`.
