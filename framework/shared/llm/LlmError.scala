package marcel.llm

import marcel.codec.MarcelCodec

/** The definitive reasons an LLM call returns no answer. A rate limit or an unavailable provider is
  * not one of them: the call returns `PortFailure.NotSent` or `PortFailure.OutcomeUnknown`, and a
  * later try may succeed.
  */
enum LlmError derives MarcelCodec:

  /** No API key is bound to the secret the client reads. An app admin binds one. */
  case MissingApiKey

  /** The provider rejected the API key. An app admin binds a valid one. */
  case InvalidApiKey

  /** The model or the provider's content filter declined to answer; `explanation` is the model's
    * own words when it gave any.
    */
  case Refused(explanation: Option[String])

  /** The answer reached the client's `maxOutputTokens` before it was complete. The same request
    * truncates again unless the limit grows or the request asks for less.
    */
  case Truncated

  /** The answer does not decode as the requested type. `mismatch` names the first field that does
    * not match; `answerExcerpt` is the start of the answer.
    */
  case InvalidOutput(mismatch: String, answerExcerpt: String)

  /** The provider refused the request for another reason, such as an unknown model, an exhausted
    * quota or a malformed conversation. `code` is the provider's own error code.
    */
  case Rejected(code: String, message: String)
