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
  set up for the app. Only the page tests need something else installed: Node.
- `marcel dev` runs the app and updates it on every save. It never returns, so
  start it in the background, unless `marcel dev status` says it already runs.
- After each group of edits, run `marcel dev status`. It waits for the start and
  the build, minutes for the first one, then prints the compile errors, or the
  address where the app runs the saved code.
- Then use the changed screen in a browser, if you have one. An app with a login
  has the administrator `dev@example.com`, password `marcel-dev`.
- The server's output is in `data/dev/app.log`. `data/dev/` holds the user's local
  data: ask before deleting it.
- `marcel dev status` does not run tests. Before you finish, run
  `marcel i18n sync` and translate what it lists (`i18n` skill), then
  `marcel app verify`, which checks the app against its contract, and the tests
  (`tests` skill). `marcel build` runs both checks, without the page
  tests, refuses a text without a translation, and builds what a host runs.
- `marcel deploy` publishes the app on the user's Fly.io account, where the first one
  creates resources that cost money, or with `--to cloud` on Marcel Cloud. Run it only
  when the user asks.
