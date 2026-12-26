# Upgrading an app built before strict URLs

Older apps could hold any `http(s)://` text with a dot in its host as a
`UrlString`. Now a `UrlString` is a link a browser can open. After a
framework upgrade, a `UrlString("...")` literal that is not one fails to
compile as "not an absolute http(s) URL", `UrlString.unsafe` throws on such
text, and a command, query or form that receives one answers `INVALID_URL`.

Done when the app compiles, its tests pass, and the app boots on its existing
data.

1. Rewrite each rejected literal or `UrlString.unsafe` argument as the link
   it meant: an absolute http(s) URL whose host is either a name whose labels
   have 1 to 63 letters, digits or inner hyphens and end in a name, or an IPv4
   address written as four plain numbers from 0 to 255 (`192.168.0.1`); an
   optional port from 1 to 65535; no credentials before `@`; and no backslash
   or control character anywhere.
   Text that is not a fixed link (a person typed it, an external system sent
   it) never becomes a literal: parse it with `UrlString.parse` where it
   enters the app and handle the `Left`.
2. Give each test that sends a rejected URL through a command, query or form
   a usable one, unless the test checks the `INVALID_URL` refusal.
3. If the app fails to boot or replay because a saved URL is rejected, stop
   and report the entity, field and saved value to the user so the data is
   corrected. Keep the URL rule and the event log as they are.
