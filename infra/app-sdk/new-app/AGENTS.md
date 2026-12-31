# AGENTS.md

This app is written with Marcel, a fullstack Scala 3 framework.

- Read `APP-CODER-AGENTS.md` before changing the app. It is the framework's
  reference, and its "Skill router" says which skill in `.agents/skills/` covers
  each kind of change.
- A new app starts with the `bootstrap-app` skill.
- The Marcel SDK is the folder that holds the `marcel` command. If `marcel` is
  not on `PATH`, ask the user where that folder is and run it by its full path.
- Where a guide names a path under `framework/`, look in the SDK's folder.
- For the signature of a framework type, find its area in the SDK's
  `framework/API-CHEATSHEET.md`, then read only that area's file. For a method,
  search `framework/api-cheatsheet/`.
- Where a guide runs `scala-cli`, run `marcel scala-cli`: it is the SDK's own copy,
  set up for the app. Only the page tests need something else installed: Node. If
  `marcel build` says they did not run, tell the user.
- `marcel dev` runs the app and updates it on every save. It never returns, so
  start it in the background, unless `marcel dev status` says it already runs.
- After each group of edits, run `marcel dev status`. It waits for the start and
  the build, minutes for the first one, then prints the compile errors, or the
  address where the app runs the saved code.
- Then use the changed screen in a browser, if you have one. An app with a login
  has the administrator `dev@example.com`, password `marcel-dev`.
- The server's output is in `data/dev/app.log`. `data/dev/` holds the user's local
  data: ask before deleting it.
- That is the only check you need while you edit. When the change and its tests are
  written, run `marcel i18n sync` and translate what it lists (`i18n` skill), then
  `marcel build`. It takes minutes. It checks the app against its contract, runs all
  its tests, refuses a text without a translation, and builds what a host runs. It
  prints one line when all is well, and otherwise only what failed, from every check
  it could run. Fix all of it before you run it again.
- `marcel app verify` is the contract check alone. `marcel build` includes it, so run
  it only to look into that check.
- `marcel deploy` publishes the app on the user's Fly.io account, where the first one
  creates resources that cost money, or with `--to cloud` on Marcel Cloud. Run it only
  when the user asks.
