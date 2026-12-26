package marcel.boot

/** Canonical `Secret` declarations for common providers. App authors declare from these (`val
  * openAiKey = KnownSecrets.openAiKey`) instead of hand-typing `Secret("OPENAI_API_KEY", ...)`, so
  * the env-var names are pinned by the framework. A platform may match those names against an app's
  * `/__marcel/schema` secrets to bind its own keys.
  *
  * Resend's pair (`RESEND_API_KEY`, `MAIL_FROM`) lives on the `ResendEmailSender` companion
  * instead, since email goes through a framework-owned effect; LLM ports are app-authored, so the
  * LLM constants live here.
  */
object KnownSecrets:
  val openAiKey: Secret = Secret("OPENAI_API_KEY", "OpenAI API key")
  val anthropicApiKey: Secret = Secret("ANTHROPIC_API_KEY", "Anthropic API key")
