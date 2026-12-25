# Page model navigation browser check

Run `tools/page-model-navigation-browser/run.sh` from the repository. It packages
this worktree's framework, starts an isolated HTTP fixture, and uses headless
Chrome to check command-confirmation navigation and a single document reload.
The driver releases each sync=2 bootstrap only after observing its startup gate.
The fixture serves sync=2 snapshots and receipts. WebSocket failure is deliberate
so the command must complete over HTTP alone.

Requires Chrome and Node.js 22.23.2, the verified fixture runtime.

Set `CHROME_BIN` if Chrome is not installed at the platform's standard path.
`PAGE_MODEL_BROWSER_PORT` selects the loopback port. Set
`PAGE_MODEL_BROWSER_OUTPUT_DIR` to an empty task-owned directory to retain the
compiled bundle, rendered DOM and server/browser logs. Otherwise the invocation
removes its temporary directory. Only processes started by that invocation are
stopped.
