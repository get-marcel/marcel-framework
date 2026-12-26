# Marcel

**30 years of software best practices that LLMs can't skip. Enforced by the
compiler and runtime.**

Marcel is a fullstack framework where LLMs can't skip the best practices our
industry has accumulated over the past 30 years: the compiler and runtime
enforce them. Apps are written in Scala 3 on both sides. An append-only event
log is the source of truth.

> [!WARNING]
> **Marcel is pre-alpha.** Any release can break apps made with an earlier one,
> and there may be no upgrade path. Do not use it in production or for data you
> cannot lose. The current release is **0.1.0**.

## Make an app

On macOS or Linux, with Java 25 or newer:

```bash
curl -fsSL https://raw.githubusercontent.com/get-marcel/marcel-framework/main/install.sh | bash
```

[`install.sh`](install.sh) puts Marcel in `~/.marcel` and adds the `marcel`
command to your `PATH`. To update, run it again, then `marcel build` in each of
your apps. To uninstall, delete `~/.marcel` and the line it added to your shell's
profile.

Open a new terminal and create an app. Running it this way needs Docker:

```bash
marcel new my-app
cd my-app
marcel build --image my-app
docker run --rm -p 8080:8080 -v my-app:/data \
  -e MARCEL_APP_NAME=my-app -e MARCEL_APP_PUBLIC_URL=http://localhost:8080/ \
  -e MARCEL_AUTH_SECRET="$(head -c 32 /dev/urandom | base64)" my-app
```

Open <http://localhost:8080/>. The first build takes a few minutes, because it
downloads the compiler and libraries. For a real app, keep one secret: the command makes a new one
each time, which signs everyone out.

To make the app yours, open its folder in a coding agent and say what it should
do.

[`infra/app-sdk/README.md`](infra/app-sdk/README.md) says more about the SDK, and
[`infra/app-image/README.md`](infra/app-image/README.md) covers hosting. The guide
is in `docs/`: clone the repository and open `docs/index.html` in a browser.

## Work on the framework

[`AGENTS.md`](AGENTS.md) holds the rules for people and agents, and
[`CONTRIBUTING.md`](CONTRIBUTING.md) says how to take part. Building needs Java 25
or newer, sbt, scala-cli and Python 3.

| Path          | Contents                                                      |
| ------------- | ------------------------------------------------------------- |
| `framework/`  | The runtime, the shared vocabulary and the app template       |
| `marcel-cli/` | Contract, scaffold, verification, description and i18n tools  |
| `infra/`      | The SDK, the app image and the app build                      |
| `contracts/`  | The HTTP contract every app serves                            |
| `docs/`       | The guide and the decision records                            |

```bash
./compile.sh
scripts/sbt.sh 'frameworkTests/testOnly marcel.test.EntityValidationsSpec'
```

## License

Marcel is under the [Functional Source License 1.1](LICENSE), with Apache 2.0 as
its future license: each version becomes Apache 2.0 two years after its release.
You can build and sell apps made with Marcel. The license does not allow a
commercial product that substitutes for Marcel, or for another product its
licensor offers that uses it.

Everything `marcel new` writes is under [MIT-0](LICENSES/MIT-0.txt), so the app's
code is yours. It comes from `framework/.skeleton`, `framework/app-project`,
`framework/APP-CODER-AGENTS.md` and `infra/app-sdk/new-app`. Its theme files use
theme values from shadcn/ui, under the MIT License.
[`THIRD-PARTY-NOTICES.md`](THIRD-PARTY-NOTICES.md) lists code from others.
