# Marcel SDK

Creates and builds Marcel apps in any folder, without the Marcel repository.

**Marcel is pre-alpha.** Any release can break apps made with an earlier one, and
there may be no upgrade path. Do not use it in production or for data you cannot
lose. `framework/version.txt` holds this SDK's version.

Needs Java 25 or newer, `curl`, and Docker for the image. Linux needs glibc 2.34
or newer, as in Debian 12, Ubuntu 22.04 and RHEL 9. The first build downloads
libraries from Maven Central, and scala-cli, Java 25 and Tailwind from GitHub.
scala-cli and Tailwind go to `~/.marcel/bin`, or `$MARCEL_HOME/bin`; a scala-cli
you installed is not used.

## Use

[`install.sh`](https://github.com/get-marcel/marcel-framework/blob/main/install.sh)
puts the SDK in `~/.marcel/sdk` and adds it to `PATH`. To place it yourself,
unpack `marcel-sdk-<version>.tar.gz` anywhere and add `marcel-sdk/` to `PATH`.

```bash
marcel new ~/my-app
cd ~/my-app
marcel dev
```

`marcel` alone lists the commands, and `marcel help COMMAND` explains one.

To make the app yours, open its folder in a coding agent and say what it should
do. `AGENTS.md` there has the framework's reference and points the agent to its skills.

### Run it while you work

`marcel dev` runs the app at <http://localhost:8080/> until you stop it, without
Docker. `--port` changes the port. On every save it rebuilds what changed, restarts
the server if it has to, and reloads the open pages. When the code does not
compile, the page shows the errors and the last working version keeps running. The
HTML of a public page follows a few seconds later; until then the browser draws it.

`marcel dev status`, in another terminal, waits until `marcel dev` has started and
every saved file is handled, then prints the app's address or what failed. It exits
with 0 when the app runs the saved code, 3 when that code fails, and 7 when
`marcel dev` is not running. It is the command for a coding agent and for scripts.
`marcel dev` itself exits with 5 when the app is already running and 6 when the port
is in use. Both exit with 4 for a wrong option and 1 when they cannot run for
another reason, such as a folder that is not an app.

If `marcel dev` stops because it has too little memory to link the page, give it
more than the default of 1 GB: `MARCEL_CLI_HEAP=2g marcel dev`.

The data, the uploads and the server's log stay in `data/dev/`, which Git ignores.
To start over, stop `marcel dev` and delete that folder. An app with a login gets
an administrator, `dev@example.com` with the password `marcel-dev`. Only this
machine can open the app. Settings such as `MARCEL_ENABLED_LOGIN_METHODS` come from
the shell, except the `MARCEL_S3_*` ones: `marcel dev` never uses a bucket.

### Build the image

```bash
marcel build --image my-app
docker run --rm -p 8080:8080 -v my-app:/data \
  -e MARCEL_APP_NAME=my-app -e MARCEL_APP_PUBLIC_URL=http://localhost:8080/ \
  -e MARCEL_AUTH_SECRET="$(head -c 32 /dev/urandom | base64)" my-app
```

Keep one secret for a real app: a new one signs everyone out.

`marcel scala-cli` runs the SDK's scala-cli with the framework's libraries, as in
`marcel scala-cli test . --platform jvm`.

`marcel build` checks the app against its contract, runs its tests, checks its
translations and writes `dist/`, a Docker build context. It prints one line when all
is well, and otherwise what failed in each check. `dist/build.log` has the full output.
The page tests in `test-js/` need Node: without it, the build goes on and warns that
they did not run. Set
`DOCKER_DEFAULT_PLATFORM=linux/amd64` to build for an amd64 host from an ARM
machine.

If the build stops because it has too little memory to link the page, give it more
than the default of 2 GB: `MARCEL_CLI_HEAP=4g marcel build`.

`infra/app-image/README.md`, inside `marcel-sdk/`, covers storage and hosting rules.

The build fails when a text in `shared/Copy.scala` has no translation in a language
the app declares. With `marcel dev` running, `marcel i18n sync` adds the entries to
`web/i18n/pt-BR.json`, and whoever writes the app, person or agent, translates them
there. The app's `i18n` skill has the rules.

The three `project.scala` files at the root and in `jvm/` and `js/` belong to
the framework. `marcel build` writes them again with the SDK's framework version,
so run it in each app after an update: until then, `marcel app verify` and
`marcel scala-cli` look for the earlier version.

### Host it on Fly.io

```bash
marcel deploy --name my-app --admin you@example.com
```

This builds the app and runs it at `https://my-app.fly.dev/`, on your own Fly
account. It needs `fly`, signed in, and Node 20.19 or newer. Fly builds the image; if
its builder fails or hangs, add `--local-only` to build with your own Docker.
The first deploy creates a Fly app and a Tigris bucket, which Fly bills you for, and
writes `fly.toml` in the app's folder. Commit that file. After that, `marcel deploy`
updates the app. The name must be free in all of Fly.

`--admin` creates the first administrator. When the app has email sign-in, the deploy
ends with a link where you choose that account's password. The link works once, for an
hour, and until the account has a password the same command gives another. Whoever opens
the link first gets the account, so make that deploy from your own terminal, not from
CI, whose log others may read. An app that can send email also sends a link to that
address. An app without sign-in needs no administrator.

An invite-only app lets nobody in until it has an administrator, and any later deploy
can add the first one. In an app with open sign-up, run it before you sign up: it can
refuse an email that is already registered. The first deploy also takes `--org` and
`--region`, which is `iad` by default and must be a region where Tigris can keep a
bucket.

If Fly says you must agree to Tigris's terms, read them and repeat the command with
`--accept-tigris-terms`. With a Fly API token, every first deploy needs it.

**A deploy does not stop the app.** The running machine answers until the new one is
ready, and is then destroyed. Reads go on, and writes wait for some seconds: about 10 in
deploys of a small app on December 29, 2026. A write that would wait longer than about 25
seconds fails. Writes wait for every health check, so in a `fly.toml` from an older
framework, set each `interval` to `2s`: with `15s`, the slowest write took 23 seconds.

With a large database, a deploy can take minutes. If computing its tables spends the CPU
credit that Fly gives a shared machine, the new one then saves some for the switch, for
about 4 minutes at most, while the running one answers. `fly logs` says so. Leave room for
both in a `wait_timeout` of your own.

In these cases a deploy stops the app while its machine is replaced, and says why:

- The running release has an older framework, which cannot hand the app over.
- The running app does not answer.
- `MARCEL_AUTH_SECRET` changed, or your `fly` cannot tell.
- The app has a volume and keeps uploaded files there, because it runs without
  `MARCEL_S3_FILE_STORAGE_BUCKET`: a copy of the volume would miss the last ones.
- The app has a volume and several process groups, or `fly.toml` renames its only one.
- `fly.toml` has no health check, or a `MARCEL_HOST` that other machines cannot reach, such
  as `0.0.0.0`.

With a `strategy` of your own under `[deploy]` in `fly.toml`, Fly follows that one.

To change `MARCEL_AUTH_SECRET`, which signs everyone out, stage it and then deploy.
Without `--stage`, Fly replaces the machine at once, the way the last deploy did. If that
did not stop the app, the new machine never gets it: the running one refuses another secret.

```bash
fly secrets set --stage --app my-app MARCEL_AUTH_SECRET="$(openssl rand -base64 32)"
marcel deploy
```

**A release that fails.** If the new machine cannot start, or its `/` answers with an error,
the running one goes on, and the deploy fails after 15 minutes, or after your own
`wait_timeout`. The new machine checks `/` itself before it writes anything, and writes wait
for some seconds meanwhile. `fly logs` says why it gave up. If the release fails later, after
it wrote something, the old machine first starts again when it takes the app back. It cannot
if the new release applied a migration that the old one does not know: then deploy a
corrected release.

**A volume for a large database.** Without one, every new machine downloads the database
from the bucket. With one, each deploy copies the volume of the running machine, and the new
machine reads only what was written since. Add this to `fly.toml` and deploy:

```toml
[[mounts]]
  source = "data"
  destination = "/data"
  initial_size = "3gb"
```

Leave room for three times the database. The bucket stays the source of truth. A deploy
creates a machine and a volume and removes the previous ones once the new release answers.
If it fails, or the new machine does not pass its health checks, it removes the new ones.
If Fly does not say whether they pass, both machines stay. The next deploy finishes one that
was interrupted after the switch, and otherwise names the machines that are left.
The new machine gets the region of the running one, and its size unless `fly.toml` has
`[[vm]]`. The new volume does not get `snapshot_retention` or `scheduled_snapshots` from
`[[mounts]]`. An app with several machines and a volume needs `strategy = "rolling"` under
`[deploy]`, which stops it.

On December 30, 2026, one deploy with a million events and a 1 GB database took 99 seconds,
with an image that was already built, and the slowest write waited 10 seconds. Fly can
refuse for a minute to delete a volume that was just copied. If it still refuses at the
end, the next deploy deletes that volume, and you pay for both until then. Do not deploy
with `fly deploy`: it stops the app to update the machine in place.

Uploaded files must be in a bucket, as in the `fly.toml` that the first deploy writes. If
yours does not set `MARCEL_S3_FILE_STORAGE_BUCKET`, first copy what is inside
`/data/files/user-content` to the bucket, under your `MARCEL_S3_FILE_STORAGE_KEY_PREFIX`:
once it is set, the app reads files only from there.

**The machine sleeps.** Fly suspends it when no connection is open, and the next visit
wakes it. On December 28, 2026, a small app was suspended 6 to 8 minutes after the
last request and answered 1 to 2 seconds after a visit. Sometimes Fly drops the
suspended state, and the app starts from zero: that visit took 14 seconds.

**Crons wake it.** For an app with crons, `marcel deploy` creates a second, minimal
machine in the same Fly app, named `cron-waker-` and a suffix. Fly starts it about once an
hour, and it asks the app when the next job is due. If that is more than 75 minutes away,
it stops. Otherwise it stays on until then, wakes the app for the job, and keeps it awake
while the job runs. The app itself needs no Fly token and depends on nothing outside your
account.

`MARCEL_WAKE_EVERY`, in the `[env]` section of `fly.toml`, changes how often Fly starts it
to `daily`, `weekly` or `monthly`, which are
[the intervals Fly has](https://docs.fly.io/machines/flyctl/fly-machine-run), or turns it
`off`. A longer interval costs less, but a job can be late by that much. Deploy again after
changing it.

**Other jobs wait.** No job runs while the app sleeps. Without crons, or with `off`, an
overdue job runs within about 10 seconds of the next visit. A background job that a visit
starts can also pause when the app falls asleep, until the next visit or wake. For an app
that needs these jobs on time, keep the machine always on.

**Frequent crons.** `marcel deploy` does not choose this for you: if crons run every 10
minutes or more often, set the app always on, as `fly.toml` says, and it gets no second
machine. At [Fly's prices](https://docs.fly.io/about/pricing) in `iad` on December 28, 2026,
the app's 1 GB machine costs $6.70 a month always on. With a cron every 10 minutes, each
wake keeps it on for about 7, so it costs $4.69, plus $2.19 for the second machine: $6.88.

To remove the app and all its data, run `fly apps destroy` and `fly storage destroy`
with the names in `fly.toml`, then delete that file.

### Host it on Marcel Cloud

```bash
marcel login
marcel deploy --to cloud --name my-app
```

Marcel Cloud is an invite-only prototype that hosts apps, so you need no Fly account.
Your computer builds the app and sends the result, without the source code. The first
deploy reserves the name and writes `marcel-cloud.json` in the app's folder. Commit that
file: after that, `marcel deploy` updates the app.

Your account becomes the app's first administrator. As on your own Fly account, the deploy
ends with a link where you choose the password for the app, and an app without sign-in shows
none. Until you choose it, every deploy prints a working link, and whoever opens it first
gets the account: choose the password before you deploy from CI, whose log others may read.
The app's machine also sleeps when nobody uses it.

### Sign in to Marcel Cloud

`marcel login` opens the browser, where you confirm that the code matches the one in
the terminal. Over SSH, open the printed address on any device. The sign-in lasts 90
days and stays in `cloud-credential.json`, which only you can read, in `~/.marcel` or
in the folder that `MARCEL_HOME` names.
`marcel whoami` shows the account, and `marcel logout` ends the sign-in.

Where no browser opens, such as in CI or for a coding agent, use a token:

```bash
marcel token create --account --name github-actions --expires 30d
```

It prints the token once, alone on standard output. Set it as `MARCEL_TOKEN`, which
wins over the sign-in. A token lasts 90 days unless `--expires` says otherwise.

`--account` makes a token for every app. `--app NAME` makes one that can read and
publish a single app, which must have had its first deploy.

`marcel token list` shows your tokens and `marcel token revoke ID` ends one. Both, and
`create`, need the browser sign-in: a token cannot make other tokens.

To use another Marcel Cloud than <https://marcel-cloud.fly.dev>, set `MARCEL_CLOUD_URL`
to its address.

These commands exit with 8 when they need a new sign-in or token, 4 for a wrong option
or setting, and 1 when they fail for another reason.

## License

Marcel is under the Functional Source License 1.1 (`LICENSE`), which becomes
Apache 2.0 two years after each release.

Everything `marcel new` writes is under MIT-0 (`LICENSES/MIT-0.txt`), so the app's
code is yours. It comes from `framework/.skeleton`, `framework/app-project`,
`framework/APP-CODER-AGENTS.md` and `infra/app-sdk/new-app`. Its theme files use
theme values from shadcn/ui, under the MIT License.
`THIRD-PARTY-NOTICES.md` lists code from others.

The app `marcel build` makes contains Marcel; keep the notices in `app.jar`,
`web/app.js` and `web/assets/third-party-libraries.txt` when you distribute it.
They cover the libraries Marcel brings, not those you add. `marcel build` writes
the last file over any of yours with that name.

## Pack it, from the Marcel repository

```bash
infra/app-sdk/build-sdk.sh <outdir>
```

It refuses uncommitted changes to anything it packs. The archive is named after
`framework/version.txt`, and `sdk/commit` inside it names the exact commit.
Nothing is published.
