---
name: "secrets"
description: "Use when a feature needs an API key, token, password, signing secret, or other credential. Covers declaring secrets in `AppSecrets`, reading them via `.value` (Either-typed), the SCREAMING_SNAKE naming convention, and how the runtime injects bound values at boot."
---

# Secrets — using API keys and other credentials

When a feature needs a credential (API key, webhook token, signing secret,
DB password), declare it in `AppSecrets` and read it via `.value`. The
runtime populates the registry at boot from the secrets bound to the app.

Secrets are **never persisted** to the event log — neither the value nor the
fact that you read one.

## Binding the values

The app reads its secrets once, at boot, from the environment variable
`MARCEL_SECRETS`: one JSON object from secret name to value. Binding or
changing a value takes a restart.

```bash
# In a shell, quote the object:
export MARCEL_SECRETS='{"STRIPE_SECRET_KEY":"...","SHIPPING_API_KEY":"..."}'
# In a `docker run --env-file` file, do not. Docker keeps the quotes, and
# the app then fails to boot:
MARCEL_SECRETS={"STRIPE_SECRET_KEY":"...","SHIPPING_API_KEY":"..."}
```

The variable is the whole set: to add or change one secret, set the object
again with every other secret still in it.

Set it with the host's own secret store (`fly secrets set`, a Docker env file
kept out of git). A platform that hosts the app may have its own screen for
this; follow its instructions. The user enters the values: name the secrets
the app needs, and never ask for a value in conversation or write one in a
file of the app.

## Secret-typed command args are auto-redacted

If a command arg is typed as a sensitive framework type such as
`effects.PresenceSecret`, its value is **automatically redacted** from the
durable log (`CommandInvoked.args` / `CommandRejected.args`) and from the
effect trace — it is replaced with a `"<redacted:xxxx>"` placeholder (a keyed,
non-reversible digest, so retries still dedupe correctly) while the key stays
visible. The handler still receives the real value. This is type-driven: any
type carrying `given SensitiveValue[T]` gets the same treatment (including
`Option`-wrapped), so you never annotate a command. Prefer a secret type over a
bare `String` for a sensitive value that must not leak into the log, and mark
your own with a one-line `given marcel.values.SensitiveValue[MySecret] with {}`. One
rule: don't give such a command a custom codec that renames its arg keys —
redaction matches keys by field name, and the runtime rejects the command
(fail-closed) if the encoding produces unknown keys.

## App-local declaration: `AppSecrets`

Apps declare needed secrets in a singleton object that extends `AppSecretsBase`:

<!-- compile-check-skip: the fixture declares the app's one AppSecrets -->
```scala
// jvm/AppSecrets.scala
package app

import marcel.boot.{AppSecretsBase, KnownSecrets, Secret}

object AppSecrets extends AppSecretsBase:
  val openAiKey = KnownSecrets.openAiKey
  val stripeKey = Secret("STRIPE_SECRET_KEY",
    "Stripe secret key (sk_...)")
  val shippingApiKey = Secret("SHIPPING_API_KEY", "Shipping rates API key")
```

Take a provider's name from `KnownSecrets` (or the provider object, such as
`ResendEmailSender.apiKey`) when the framework declares one, so every app
uses the same name.

Declare them on `AppMain`. `AppSecrets.all` is macro-derived: it lists the
`Secret` vals in declaration order.

<!-- compile-check-skip: an override, which compiles only inside AppMain -->
```scala
override def declaredSecrets: List[Secret] = AppSecrets.all
```

The runtime publishes the declared secrets over `GET /__marcel/schema`
(`secrets: [{name, description, present}]`): a name with `present: false` is
declared and not bound. Add a `val`
to declare a secret; remove it to drop the declaration.

## Reading a secret — required by default

`AppSecrets.<name>.value` returns `Either[OperationError, String]`. When the
secret isn't bound to this app, you get a defect with code `MISSING_SECRET`,
ready to short-circuit the command with no per-call boilerplate. The app user
reads the framework's generic server-error sentence; the event log, the app
log and the incident feed name the missing secret. That sentence is framework
copy, so it is NOT a definition in your `shared/Copy.scala`; every sentence
YOUR app writes is (see the `i18n` skill). Chain it with `map` or
`flatMap` so a missing secret rejects the command before any port call; the
`http-request` skill shows the whole handler:

<!-- compile-check -->
```scala
def shippingAuthHeaders: Either[OperationError, Map[String, String]] =
  AppSecrets.shippingApiKey.value.map(key => Map("Authorization" -> s"Bearer $key"))
```

This treats every declared secret as required. If you genuinely need an
optional secret (rare — usually a code smell), drop to the lower-level
`marcel.boot.Secrets.get(name): Option[String]`.

## Naming convention

Name secrets after the **service and credential type**, in `SCREAMING_SNAKE`:

- `OPENAI_API_KEY`
- `ANTHROPIC_API_KEY`
- `STRIPE_SECRET_KEY`
- `SENDGRID_API_KEY`
- `WEBHOOK_SIGNING_SECRET`

Don't name them after HTTP headers (`AUTHORIZATION_HEADER`) or include
protocol details. The name describes the credential, not how it's used.

## Bearer prefix and other transformations

Store the **raw key** as the secret value. Add transformations (`Bearer `
prefix, `Basic` base64 encoding, hashing) in code when you build the request:

<!-- compile-check -->
```scala
// Stored secret value: "sk-abc123..."
def bearerAuthorization(key: String): Map[String, String] =
  Map("Authorization" -> s"Bearer $key")

// Stored secret value: "user:pass"
def basicAuthorization(userAndPassword: String): Map[String, String] =
  val encoded = java.util.Base64.getEncoder.encodeToString(userAndPassword.getBytes)
  Map("Authorization" -> s"Basic $encoded")
```

Storing only the raw key keeps the value reusable across endpoints that need
different formats (Bearer vs raw vs query param).

## Don't do this

- **Don't read env vars or sys props for secrets.** Declare them in
  `AppSecrets`. A raw environment variable is invisible to
  `/__marcel/schema` and to the missing-secret error.
- **Don't put secret values in `EventDraft`, command args, or logs.** Args
  and events are persisted to the event log. Read the secret inside `handle`,
  use it to build the request, and discard it.
- **Don't reach for `Secrets.get(name)` to dodge the `Either`.** The
  `MISSING_SECRET` defect from `.value` already tells the app user and the
  developer what they need. Just propagate it.
- **Don't store the `Bearer ` prefix in the secret value.** Add it in code.

## Testing handlers that read secrets

A scenario starts with no app secret bound, so a handler that reads one
needs a runtime test (`tests` skill, Layer 2). Bind dummy values through
`RuntimeOptions.secrets` when the runtime is created; leave a name out to
assert the `MISSING_SECRET` rejection by its code
(`FrameworkErrors.MissingSecret`), never by its framework-owned sentence.
The `http-request` and `llms` skills show the whole spec.

<!-- compile-check -->
```scala
val shippingTestOptions = AppStartup.optionsIO(AppMain).map(appOptions =>
  appOptions.copy(secrets = Map(AppSecrets.shippingApiKey.name -> "test-key"))
)
```
