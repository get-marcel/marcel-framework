# Marcel

**30 years of software best practices that LLMs can't skip. Enforced by the
compiler and runtime.**

Marcel is a fullstack framework where LLMs can't skip the best practices our
industry has accumulated over the past 30 years: the compiler and runtime
enforce them. Apps are written in Scala 3 on both sides. An append-only event
log is the source of truth.

Marcel is in early development, and its interfaces change without notice.

## Make an app

With Java 21 or newer, sbt, [scala-cli](https://scala-cli.virtuslab.org/install)
and Docker:

```bash
infra/app-sdk/build-sdk.sh /tmp/marcel
tar -xzf /tmp/marcel/marcel-sdk-*.tar.gz -C /tmp/marcel
/tmp/marcel/marcel-sdk/marcel new ~/my-app
```

[`infra/app-sdk/README.md`](infra/app-sdk/README.md) explains how to build and
run it. [`infra/app-image/README.md`](infra/app-image/README.md) covers hosting.
Open `docs/index.html` in a browser for the guide.

## Work on the framework

`AGENTS.md` holds the rules for people and agents.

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
