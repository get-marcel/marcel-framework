# AGENTS.md

This app is written with Marcel, a fullstack Scala 3 framework.

- Read `APP-CODER-AGENTS.md` before changing the app. It is the framework's
  reference, and its "Skill router" says which skill in `.agents/skills/` covers
  each kind of change.
- A new app starts with the `bootstrap-app` skill.
- The Marcel SDK is the folder that holds the `marcel` command. If `marcel` is
  not on `PATH`, ask the user where that folder is and run it by its full path.
- Where a guide names a path under `framework/`, look in the SDK's folder. The
  SDK has no `framework/api-cheatsheet/`: search `framework/shared/` and
  `framework/js/` instead.
- Where a guide runs `scala-cli`, run `marcel scala-cli`: it is the SDK's own copy,
  set up for the app. Only the page tests need something else installed: Node.
- `marcel app verify` checks the app, and `marcel build` checks, tests and
  builds it.
