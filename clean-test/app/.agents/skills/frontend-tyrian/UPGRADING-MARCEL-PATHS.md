# Upgrading app code that names a framework route

Every app-server route that only Marcel calls moved under `__marcel/`:
commands, queries, `db`, `schema`, `ws/commits`, `admin/`, the shell files
(`app.js`, `app.css`, `boot.js`, `theme-presets.css`) and the auth API
(`POST auth/login` is now `POST __marcel/auth/login`). The auth pages
(`auth/<page>`), `webhooks/<name>` and `assets/` kept their paths. After a
framework upgrade a string URL naming an old path still compiles, then answers
404 at runtime.

`web/index.html` keeps its shell-file references as written (`src="app.js"`):
the server links them under `__marcel/` when it serves the page.

This guide applies to every app; `../users-and-auth/UPGRADING-AUTH-PATHS.md`
covers `web/auth-*` files. Done when no file under `js/`, `shared/`, `jvm/`,
`test/`, `test-js/` or `web/` (other than `web/auth-*` and the shell-file
references in `web/index.html`) names a moved route without `__marcel/`;
every relative `url(...)` target in `app.css.src` starts with `../`; and every
URL that `web/boot.js` or `web/theme-presets.css` resolves against its own
location has one more `../`. Report each file and URL you changed.

1. Search those directories, outside `web/index.html`'s shell-file references,
   for string URLs whose path, after any `./`, `/`, `../` or app root, starts
   with a moved route. An auth URL is moved when the code requests it
   (`fetch`, a form `action`, a POST): `config`, `login`, `register`,
   `logout`, `me`, `change-password`, `forgot-password`, `reset-password`,
   `accept-invitation`, `membership`, `request-access`, `oauth/complete`,
   `bootstrap` and `api/people`.
2. Put `__marcel/` in front of each match: `fetch('auth/change-password')`
   becomes `fetch('__marcel/auth/change-password')`, and
   `"/commands/placeOrder"` becomes `"/__marcel/commands/placeOrder"`. A link
   or redirect that opens an auth page keeps its URL.
3. The stylesheet is now served from `__marcel/app.css`, so in `app.css.src`
   put `../` in front of each relative `url(...)` target:
   `url('assets/hero.png')` becomes `url('../assets/hero.png')`. A target that
   starts with `/`, `../`, `data:` or a scheme stays, and so does every
   `@import`, which the build resolves.
4. `boot.js` and `theme-presets.css` are now served from `__marcel/` too, one
   segment deeper. In `web/boot.js` and `web/theme-presets.css`, put `../` in
   front of each relative URL that resolves against the file's own location:
   an `import` or `url(...)` target, or a URL built from `import.meta.url` or
   `document.currentScript.src`. `import('./assets/startup.js')` becomes
   `import('../assets/startup.js')`. A URL that `fetch`, a link or `location`
   resolves against the page stays.
