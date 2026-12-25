# Marcel SDK

Creates and builds Marcel apps in any folder, without the Marcel repository.

Needs Java 21 or newer, [scala-cli](https://scala-cli.virtuslab.org/install),
`curl`, `unzip`, and Docker for the image. The first build downloads libraries from
Maven Central, and Java 25 and Tailwind from GitHub.

## Use

Unpack `marcel-sdk-<version>.tar.gz` anywhere and add `marcel-sdk/` to `PATH`.

```bash
marcel new ~/my-app
cd ~/my-app
marcel build --image my-app
docker run --rm -p 8080:8080 -v my-app:/data \
  -e MARCEL_APP_NAME=my-app -e MARCEL_APP_PUBLIC_URL=http://localhost:8080/ \
  -e MARCEL_AUTH_SECRET="$(openssl rand -base64 32)" my-app
```

Keep one secret for a real app: a new one signs everyone out.

`marcel build` checks the app against its contract, runs its JVM tests and
writes `dist/`, a Docker build context. Set
`DOCKER_DEFAULT_PLATFORM=linux/amd64` to build for an amd64 host from an ARM
machine.

It does not run the page tests in `test-js/`. With Node installed, run them
from the app's folder:

```bash
COURSIER_REPOSITORIES="ivy2Local|central|file:///path/to/marcel-sdk/sdk/maven" \
  scala-cli --power test . --platform scala-js
```

`infra/app-image/README.md`, inside `marcel-sdk/`, covers storage, hosting rules
and Fly.io. Git ignores `dist/`, so keep `fly.toml` in the app's folder and
deploy from there with `fly deploy dist --config ../fly.toml --ha=false`.

The build fails when a text in `shared/Copy.scala` has no entry in
`web/i18n/pt-BR.json`. Add the entry by hand, keyed by the English text.

The three `project.scala` files at the root and in `jvm/` and `js/` belong to
the framework. An app builds with the framework version of the SDK that builds
it, whatever version those files name.

## Pack it, from the Marcel repository

```bash
infra/app-sdk/build-sdk.sh <outdir>
```

It refuses uncommitted changes to anything it packs. The archive is named after
`framework/version.txt`, and `sdk/commit` inside it names the exact commit.
Nothing is published.
