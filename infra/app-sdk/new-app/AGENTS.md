# AGENTS.md

This app is written with Marcel, a fullstack Scala 3 framework.

- Read `APP-CODER-AGENTS.md` before changing the app. It is the framework's
  reference, and its "Skill router" says which skill in `.agents/skills/` covers
  each kind of change.
- A new app starts with the `bootstrap-app` skill.
- `marcel` comes from the Marcel SDK. Where a guide names a path under
  `framework/`, look in the SDK's folder.
- `marcel app verify` checks the app, and `marcel build` checks, tests and
  builds it.
