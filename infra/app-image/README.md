# Standalone app image

Runs one Marcel app as one container, without a hosting
platform. The image is provider-neutral: any host that keeps a container
running and terminates TLS in front of it can serve the app.

**Marcel is pre-alpha.** Any release can break apps made with an earlier one, and
there may be no upgrade path. Do not use it in production or for data you cannot
lose.

## Build

```bash
infra/build-app.sh <workspace-dir> <outdir>
docker build --platform linux/amd64 -t my-app -f infra/app-image/Dockerfile <outdir>
```

The build starts Java once to record the framework and library classes every app
loads, and how the framework's code runs while a small built-in app answers
requests for 20 seconds. An app's own classes are not in this cache and load as
before. The image keeps it compressed in `/opt/marcel/startup.aot.gz`, about 34 MB,
because small hosts read their disk slowly. Each start expands it to about 135 MB in
`/tmp`.

The cache shortens the start. On December 27, 2026, a blank app on a Fly
`shared-cpu-1x` Machine with 1 GB started in about 11 s with a cache made without
that load and 14 s with no cache, with both of Java's compilers.

With two or more CPUs, the recorded load lets an app answer more requests in its
first seconds. With one CPU the load does not help: compared with a cache made
without it, the start takes up to 0.1 s longer in a local container, and the app uses
about 20 MB more memory and 20 MB more of `/tmp`.

With one CPU, Java runs with its quick compiler only
(`-XX:TieredStopAtLevel=1`), because the slow one takes the CPU that the start
needs. On December 30, 2026, a small app on a Fly `shared-cpu-1x` Machine with 1 GB
took 9.9 to 10.8 s for the first start on a new Machine and 5.6 to 7.2 s for later
ones. With both compilers, on another Machine, it took 13.1 to 13.4 s, first start
included.

The price is slower code later. In a container with one core, preparing the tables
again from 1 million events took 58 s instead of 39 s, and after a minute of
constant load the app answered about 900 requests per second instead of 1,400. To
use both compilers, set `_JAVA_OPTIONS=-XX:TieredStopAtLevel=4`, under `[env]` in
`fly.toml` or with `docker run -e`.

Give `/tmp` at least 150 MB of free space. In a `tmpfs`, which needs the `exec`
option, the expanded cache counts against the container's memory limit. To go
without the cache, delete the `RUN` step that makes it from your copy of the
`Dockerfile`.

When a start cannot expand the cache, the app still works but starts slower, and
prints `WARNING: no startup cache`. A build that cannot make the cache prints that
too, but Docker hides it in a terminal unless you pass `--progress=plain`;
`marcel build --image` checks the finished image and warns there. Java also
ignores the cache when `app.jar` changes after the build, or when its maximum
heap, half of the container's memory, passes about 32 GB.

## Configure

| Variable                | Value                                                        |
| ----------------------- | ------------------------------------------------------------ |
| `MARCEL_APP_NAME`       | The app's name                                               |
| `MARCEL_APP_PUBLIC_URL` | The URL people open, such as `https://my-app.fly.dev/`       |
| `MARCEL_AUTH_SECRET`    | `openssl rand -base64 32`; keep it, changing it signs people out |

People see the app in Portuguese, unless its `jvm/AppMain.scala` overrides
`locales`. Set `MARCEL_LOCALE=en` to show one container in English.

The image sets `MARCEL_PROMOTION=at-boot`: with no supervisor to promote it, the
app starts accepting writes on its own. It refuses to boot without an auth
secret.

## Choose where the data lives

**One machine with a disk.** Mount a volume at `/data`, writable by uid 10001.
The SQLite log and uploaded files live there; back it up.

```bash
docker run -d --restart unless-stopped -p 8080:8080 -v my-app:/data \
  -e MARCEL_APP_NAME=my-app -e MARCEL_APP_PUBLIC_URL=http://localhost:8080/ \
  -e MARCEL_AUTH_SECRET="$SECRET" my-app
```

**An S3-compatible bucket.** The bucket holds the canonical log and the local
disk is disposable. The bucket must support conditional writes (`If-Match`,
`If-None-Match`) with strong consistency. Its endpoint must also answer at
`<bucket>.<endpoint host>`, which a self-hosted server may need to be told.

| Variable                             | Value                                      |
| ------------------------------------ | ------------------------------------------ |
| `MARCEL_APP_ID`                      | A fixed name for the app inside the bucket |
| `MARCEL_S3_EVENT_LOG_BUCKET`         | Bucket name                                |
| `MARCEL_S3_FILE_STORAGE_BUCKET`      | Bucket for uploaded files                  |
| `MARCEL_S3_FILE_STORAGE_KEY_PREFIX`  | `files/` when both share one bucket        |
| `AWS_ENDPOINT_URL_S3`                | Endpoint, unless the bucket is on AWS      |
| `AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY`, `AWS_REGION` | Credentials and region |

Once the log has 5,000 events, the app also keeps a compressed copy of its
database file in the bucket and renews it as the log grows. A machine with an
empty disk starts from that copy and reads only the events after it. The copy is
a cache: delete `<app id>/COPY` and `<app id>/copies/` and the next start reads
the whole log. Making one needs free disk space of twice the database file.

## Rules for any host

- Run exactly one container per app. With a bucket, a second one waits, without
  answering HTTP, until the first releases its lease.
- Deploy by stopping the old container before starting the new one. Blue-green
  and canary deploys never become healthy, except on Fly with a bucket.
- With a bucket, a new container with a disk of its own can start first. It
  prepares the database while the old one serves and prints `standby: ready` when
  it is done. Stop the old one then, and the new one answers shortly after.
- On Fly, a new Machine with a disk of its own takes the app over by itself once
  it is ready, and requests keep being answered meanwhile. Stop the old Machine
  after the new one answers, as `fly deploy --strategy bluegreen` does. Writes
  wait until Fly routes to the new Machine, so check its health every 2 seconds.
  Leave `MARCEL_HOST` unset, or set it to an address that IPv6 reaches. A
  running job delays the switch, and one that never ends prevents it. Writes
  also wait for commands that already run, so a slow one can make others fail.
  The first release that can do this cannot ask an older one for the app: stop
  the old Machine yourself that once, after the new one prints `standby: ready`.
  If the new Machine dies after it wrote, the old one exits with a failure and
  must be restarted, which is what Fly does by default.
- On Fly, a shared Machine that spent its CPU credit on the preparation first saves
  some, almost idle, for about 4 minutes at most. It logs that, and prints
  `standby: ready` only afterwards. Do not stop the old Machine before that line, or
  the new one takes the app over at a fraction of its speed. Leave room for this
  wait in `--wait-timeout`.
- The new disk may be empty or a copy of the old one's. Make the copy with a
  snapshot of the whole volume at one instant, which is safe while the app runs.
  `cp` or `rsync` on the files of a running app is not safe: they can copy a
  broken database, and the app does not detect it.
- Stop with SIGTERM, which releases the lease. After a crash the replacement
  waits up to 30 seconds for the lease to expire, so give health checks at
  least 60 seconds of grace.
- Crons run only while the container runs. A cron that came due while it was
  down runs once when it returns.
- To let a host that sleeps wake the app in time, `GET /__marcel/next-job` answers
  `{"secondsUntilNextJob": 1200}`, or `null` with no job pending, to anyone. While a job
  is running or almost due it holds the answer for up to 20 seconds and then says `0`
  if it still is: ask again at once, so that the host sees an open request.
- `GET /` is the health check. The proxy in front must keep `Host` and send
  `X-Forwarded-Proto`.

## Put a CDN in front

Optional, for an app with static pages (`StaticPage`). They carry
`CDN-Cache-Control`: a CDN may answer with its copy for a minute, and for a day
more while it asks the app for a new one or the app is down. Browsers still check
for a new version, and the app sets no cookie. No deploy has to clear the CDN: a
new page appears after the next visit that finds the copy older than a minute.

A file under `/assets/` answers in one of two ways:

- With the `?v=` that a static page adds to it, the address names that exact
  content, so a CDN and browsers may keep it for a year without checking.
- With any other address, it follows the rule of the pages above.

Cloudflare does not keep HTML by default. Add one
[Cache Rule](https://developers.cloudflare.com/cache/how-to/cache-rules/) for the
addresses of the static pages only, such as `/`:

- Cache eligibility: **Eligible for cache**.
- Edge TTL: **Use cache-control header if present**.
- Cache key, query string: **Ignore query string**. Otherwise each link with its
  own `?utm_source=` or `?fbclid=` counts as another page and reaches the app.

Do not include the app's own pages: they are written for each visit. The directives
are described in
[CDN-Cache-Control](https://developers.cloudflare.com/cache/concepts/cdn-cache-control/)
and [Revalidation](https://developers.cloudflare.com/cache/concepts/revalidation/).
Check the result with `curl -sI`: from the second request on, `cf-cache-status` is
`HIT`, `UPDATING` or `STALE`.

A health check at `/` that goes through the CDN says nothing about the app. Point it
at the app itself.

## Fly.io

`marcel deploy`, described in `infra/app-sdk/README.md`, does everything in this
section. It uses one Machine, suspended while no connection is open, a Tigris bucket
and, for an app with crons, a second Machine that wakes the first for them. The bucket
needs a Fly organization on the pay-as-you-go plan, and the first one asks you to accept
Tigris's terms.

A blank app with sign-up ran on an always-on Machine on December 25, 2026. It used
about 250 MB for Java, and kept its data through a restart, a deploy and a SIGKILL.

Files people upload go to the same bucket, under `files/`, and survive a
restart. **A file's address asks for no login:** it holds a random id, and
anyone who has the link opens the file.

To do it by hand, copy [`fly.toml`](fly.toml) to `<outdir>`, beside a copy of the
`Dockerfile`, and replace `@APP@`, `@REGION@` and `@BUCKET@`. These steps do not create
the second Machine, which only `marcel deploy` does, so for crons on time keep the app
always on, as `fly.toml` says:

```bash
cd <outdir>
fly apps create my-app
fly storage create --app my-app --name my-app-data   # sets the AWS_* secrets
npx @tigrisdata/cli buckets set-locations my-app-data --locations iad
fly secrets set --app my-app MARCEL_AUTH_SECRET="$(openssl rand -base64 32)"
fly deploy --ha=false                                # one Machine, not two
```

`fly storage create` prints the bucket's keys once. Export them as
`AWS_ACCESS_KEY_ID` and `AWS_SECRET_ACCESS_KEY` for the `tigris` command, and
keep them out of the repository.

If Fly's remote builder refuses the build with `ensure depot builder failed
(status 422)`, build with your own Docker: `fly deploy --ha=false --local-only`.

Set the location before the first deploy, because an app refuses to start on a Global
or dual-region bucket. Tigris buckets start as Global, where reads and conditional
writes are strongly consistent only within one region. A single-region bucket keeps them
strong wherever the Machine runs, so two writers can never both win the lease.

To move an app that already runs on a Global bucket, stop all its Machines, set the
location, and start it in the region where it ran last. Tigris leaves stored objects
where they are and puts only what is written from then on in the new location. That is
enough for the two objects that decide what the log is, `LEASE` and `HEAD`, because the
app writes both again when it starts. Before that, another region can still read an old
`HEAD`. The other objects of the log never change.

The first deploy that uses this framework over an older one needs the default `rolling`
strategy. From then on, `fly deploy --ha=false --strategy bluegreen --wait-timeout 15m`
releases without refusing requests. It needs a Machine without a volume, since
[Fly does not offer it for one that has a volume](https://docs.fly.io/reference/configuration),
and a health check in `fly.toml`. For an app with a volume, `marcel deploy` does the same:
it gives a new Machine a copy of the volume, and removes the old Machine once the new one
answers.

To change `MARCEL_AUTH_SECRET` later, stage it, and then run `marcel deploy`, or
`fly deploy --ha=false --strategy rolling` by hand:

```bash
fly secrets set --stage --app my-app MARCEL_AUTH_SECRET="$(openssl rand -base64 32)"
```

Without `--stage`, Fly replaces the machine at once with the strategy of the last
deploy. If that was `bluegreen`, the new machine never gets the app, because the
running one refuses a machine with another secret.

References:
[configuration](https://docs.fly.io/reference/configuration),
[availability](https://docs.fly.io/apps/app-availability),
[when a Machine sleeps](https://docs.fly.io/reference/fly-proxy-autostop-autostart),
[what suspending keeps](https://docs.fly.io/reference/suspend-resume),
[Tigris](https://docs.fly.io/tigris),
[bucket consistency](https://www.tigrisdata.com/docs/objects/consistency/),
[bucket location](https://www.tigrisdata.com/docs/cli/buckets/set-locations/),
[request headers](https://docs.fly.io/networking/request-headers).
