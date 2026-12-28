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
loads. An app's own classes are not in this cache and load as before. The image
keeps it compressed in `/opt/marcel/startup.aot.gz`, about 28 MB, because small
hosts read their disk slowly. Each start expands it to about 112 MB in `/tmp`. On
December 27, 2026, a blank app on a Fly `shared-cpu-1x` Machine with 1 GB started
in about 11 s with the cache and 14 s without.

Give `/tmp` at least 120 MB of free space. In a `tmpfs`, which needs the `exec`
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

## Rules for any host

- Run exactly one container per app. With a bucket, a second one waits, without
  answering HTTP, until the first releases its lease.
- Deploy by stopping the old container before starting the new one. Blue-green
  and canary deploys never become healthy.
- Stop with SIGTERM, which releases the lease. After a crash the replacement
  waits up to 30 seconds for the lease to expire, so give health checks at
  least 60 seconds of grace.
- Crons run only while the container runs. A cron that came due while it was
  down runs once when it returns.
- `GET /` is the health check. The proxy in front must keep `Host` and send
  `X-Forwarded-Proto`.

## Fly.io

This uses one always-on Machine in Ashburn (`iad`) and a Tigris bucket. The
bucket needs a Fly organization on the pay-as-you-go plan, and the first one
asks you to accept Tigris's terms.

A blank app with sign-up ran this way on December 25, 2026. It used about
250 MB for Java, and kept its data through a restart, a deploy and a SIGKILL.

Files people upload go to the same bucket, under `files/`, and survive a
restart. **A file's address asks for no login:** it holds a random id, and
anyone who has the link opens the file.

Save as `fly.toml` in `<outdir>`, beside a copy of the `Dockerfile`:

```toml
app = "my-app"
primary_region = "iad"
kill_signal = "SIGTERM"
kill_timeout = 30

[env]
  MARCEL_APP_NAME = "my-app"
  MARCEL_APP_ID = "my-app"
  MARCEL_APP_PUBLIC_URL = "https://my-app.fly.dev/"
  MARCEL_S3_EVENT_LOG_BUCKET = "my-app-data"
  MARCEL_S3_FILE_STORAGE_BUCKET = "my-app-data"
  MARCEL_S3_FILE_STORAGE_KEY_PREFIX = "files/"
  MARCEL_TRUSTED_PROXY_HOPS = "2" # Fly appends its own address
  AWS_REGION = "auto"

[http_service]
  internal_port = 8080
  force_https = true
  auto_stop_machines = "off"
  auto_start_machines = true
  min_machines_running = 1

  [[http_service.checks]]
    method = "GET"
    path = "/"
    interval = "15s"
    timeout = "5s"
    grace_period = "60s"

[[restart]]
  policy = "always"

[[vm]]
  size = "shared-cpu-1x"
  memory = "1gb"
```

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

Set the location before the first deploy, because it applies only to new
objects. Tigris buckets start as Global, where reads and conditional writes are
strongly consistent only within one region. A single-region bucket keeps them
strong wherever the Machine runs, so two writers can never both win the lease.

Keep the default `rolling` deploy strategy. References:
[configuration](https://docs.fly.io/reference/configuration),
[availability](https://docs.fly.io/apps/app-availability),
[Tigris](https://docs.fly.io/tigris),
[bucket consistency](https://www.tigrisdata.com/docs/objects/consistency/),
[bucket location](https://www.tigrisdata.com/docs/cli/buckets/set-locations/),
[request headers](https://docs.fly.io/networking/request-headers).
