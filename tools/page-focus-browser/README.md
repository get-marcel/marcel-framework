# Page focus browser check

CI runs `tools/page-focus-browser/run.sh`. Rerun it after changing `PageFocus`, the busy state of
`Button`, or how `FormUi` locks its fields while a form submits.

It starts a small app in headless Chrome, presses real keys, answers the app's commands from the
page, and checks where the keyboard focus is while a command is on its way, after a refusal, and after the focused button, row
or form left the page.

It uses the Chrome helper of `tools/native-input-feedback-browser`. Set `CHROME_BIN` if Chrome is
not installed at the platform's standard path.
