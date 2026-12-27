---
name: "inspect-app-log"
description: "Use whenever the user reports that the running app is broken, misbehaving, throwing errors, returning unexpected results, or 'not working' — e.g. 'isso aqui não tá funcionando', 'apareceu um erro', 'cliquei em X e nada acontece', 'tá dando erro 500', 'o comando não salvou'. Before guessing or editing code, read the runtime failures the app recorded, then reproduce the report in a MarcelSimulator scenario."
---

# inspect-app-log — read what the running app recorded first

When the user says the app is broken, find out what actually happened
before reading handler code or proposing a fix.

You see the running app through two things:

- **The incident feed**: the app process's recent runtime failures,
  each with its kind, name and message, and a stack trace when code threw
  (commands, queries, webhooks, browser errors). It records commands
  and queries that threw (the caller sees `HANDLER_THREW` or `QUERY_THREW`),
  webhooks that threw (the provider sees a 5xx), jobs and tracked effects
  that failed terminally, and errors the browser client reported. The feed
  lives in the app process's memory: it keeps the latest 100 distinct
  failures (repeats are counted) since that process last started. Read it
  with your runtime-log tool when you have one. Otherwise a person who holds
  `marcel:admin` opens `GET /__marcel/admin/incidents` while signed in to the
  app. The process output (`data/dev/app.log` under `marcel dev`,
  `docker logs`, `fly logs`) has the same stack traces, and what happened before the last restart.
- **A MarcelSimulator scenario** that replays the user's steps in-process
  (`tests` skill). It shows every rejection with its typed
  `OperationError`, every committed event and the resulting state.

## Steps

1. Read the feed. When it lists a failure matching the report, the
   stack trace names the file and line that threw. Fix the cause there.
2. When the feed has nothing matching, no retained failure explains the
   report. The failure may predate the last restart or have fallen out of
   the feed; or the request was rejected with a typed error, succeeded with
   the wrong result, or was never sent by the UI. A feed you could not read
   is not an empty feed. Either way, write a scenario that
   performs the user's steps and asserts the outcome the user expected. Run
   it; the failure shows the rejection code or the state that differs.
3. In your reply, quote what you found: the incident's message and the
   relevant stack-trace lines, or the rejection code and the scenario
   assertion that failed. When the feed had nothing matching, say so.

## Where a rejection comes from

A `CommandRejected` carries `errors: List[OperationError]`. Each error has
a `code`, a `message` (the sentence the user saw) and an optional technical
`detail`. Three places produce them: the command's spec before the
handler runs (argument validation, `access`, `validate`), the handler
itself, and the writer after the handler returns (invariants, `@uniqueKeys`,
write rules, write constraints and async write scopes). Search the code for the rejection's `code` to find which one.

## Not for: build errors

A compile, test or bundle failure comes from the build, not the running
app. Fix it from the build output.
