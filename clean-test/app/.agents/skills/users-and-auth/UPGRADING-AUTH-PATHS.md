# Upgrading an app that shadows an auth page

The auth pages stay at `/auth/<page>`, but their scripts and every auth API
route moved under `/__marcel/auth/`: `/auth/login.js` is now
`/__marcel/auth/login.js`, and `POST /auth/login` is now
`POST /__marcel/auth/login`. After a framework upgrade a shadowed page still
asks the old paths, which answer 404, so its sign-in, registration, reset or
invitation stops working while the app compiles.

This guide applies only when the app's webDir has a `web/auth-*.html` or
`web/auth-*.js` file. Done when no such file names a script or an auth API
route outside `/__marcel/auth/` or a shell file outside `/__marcel/`, and
every app root a script computes from its own location is the app root.
Report each file and URL you changed.

1. In each `web/auth-*.html`, point the page's `<script src>` at its new
   path: `login.js` becomes `../__marcel/auth/login.js`. From
   `web/auth-oauth-finish.html`, `finish.js` becomes
   `../../__marcel/auth/oauth/finish.js`. A `<link href>` to a shell file
   (`app.css`, `theme-presets.css`) becomes `../__marcel/<file>`, and
   `../../__marcel/<file>` from `web/auth-oauth-finish.html`.
2. In each `web/auth-*.js`, a URL that climbs from the script's own location
   (`import.meta.url`, `document.currentScript.src`) to the app root gains one
   `../`, since the script moved one segment deeper: in `web/auth-landing.js`,
   `new URL('../', import.meta.url)` becomes
   `new URL('../../', import.meta.url)`, so `appRoot` is the app root again.
3. In each `web/auth-*.html` and `web/auth-*.js`, rewrite every URL that
   names an auth API route, such as `config`, `login`, `register`,
   `forgot-password`, `reset-password`, `accept-invitation`, `membership`,
   `request-access`, `logout` or `api/people`. One relative to the page gets
   the `../__marcel/auth/` prefix (`fetch('config')` becomes
   `fetch('../__marcel/auth/config')`); from the OAuth finish page it gets
   `../../__marcel/auth/` (`complete` becomes
   `../../__marcel/auth/oauth/complete`). One built from the app root
   (`appRoot + 'auth/membership'`) becomes
   `appRoot + '__marcel/auth/membership'`.
4. Keep page-relative links to the auth pages (`/auth/login`, `register`,
   `../`) and script-relative imports of `landing.js` as they are.
