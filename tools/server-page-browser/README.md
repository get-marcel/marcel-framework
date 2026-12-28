# Server page browser check

CI runs `tools/server-page-browser/run.sh`. Rerun it after changing `ServerHtml`, the vendored
Snabbdom, `ImperativeWidget` or how the shell draws its first frame.

It writes a page of a small app as the server does, starts the app over it in headless Chrome with
stand-ins for the server's answers, and checks that:

- no element is replaced, and what a visitor typed, chose, opened or closed before the app started
  stays and reaches the app, while a control nobody touched reports nothing;
- the app hears an event that a widget emits while it mounts;
- an unreachable server is announced above the server's page;
- a slow read holds the page for a limited time, and for as long as it takes once the visitor has
  typed something.

`index.html` writes the page and opens `page.html`, where each scenario of `driver.ts` is one load.

It uses the Chrome helper of `tools/native-input-feedback-browser`. Set `CHROME_BIN` if Chrome is
not installed at the platform's standard path.
