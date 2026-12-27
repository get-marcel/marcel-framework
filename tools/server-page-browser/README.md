# Server page browser check

Rerun `tools/server-page-browser/run.sh` after changing `ServerHtml`, the vendored Snabbdom or how
the shell draws its first frame.

It shows a small Tyrian page as the server writes it, starts the app over it in headless Chrome and
checks that no element is replaced, that listeners work, and that what a visitor typed, ticked or
chose before the app started reaches both the controls and the app's model.

It opens the page with the Chrome helper of `tools/native-input-feedback-browser`. Set `CHROME_BIN`
if Chrome is not installed at the platform's standard path.
