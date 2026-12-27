---
name: "llms"
description: "Use when a feature calls an LLM (AI): a chatbot or assistant, generated text, or a typed result such as exercises, tags, a classification or an extraction. Builds the port with the framework's `marcel.llm.LlmClient` (OpenAI or Anthropic, native structured output into a case class, typed `LlmError`), wires it into `CommandPorts`, maps failures to app errors, tests it with a canned port, and shows a Markdown and LaTeX reply with `marcel.ui.Markdown`. Read `external-effect` first if you haven't."
---

# LLMs — typed answers from OpenAI or Anthropic

Call every LLM through `marcel.llm.LlmClient`, which the framework already
ships: no dependency to add, no other LLM library. Wrap it in a port
(`external-effect`): a trait, a Live class that holds the client, and a
`_!` method whose body is one client call. A handler that calls the client
directly fails `marcel app verify`.

The client gives two calls, both returning
`Either[PortFailure[LlmError], A]`:

- `generate[T](instructions, prompt, history)` returns a `T`, a case class
  you declare. The provider constrains the model to `T`'s JSON Schema and the
  client decodes the answer. Use it whenever code reads the answer: a list,
  a label, a score, a choice.
- `complete(instructions, prompt, history)` returns text, for a reply the
  person reads as is, such as a chat message.

`prompt` is the newest user message; `history` is the earlier
`LlmTurn.User` / `LlmTurn.Assistant` turns, oldest first.

## Pick the model

Use these unless the user names another model:

| Provider | Model | Secret |
| --- | --- | --- |
| OpenAI | `LlmModel.OpenAi("gpt-6-luna")` | `KnownSecrets.openAiKey` |
| Anthropic | `LlmModel.Anthropic("claude-haiku-5-5")` | `KnownSecrets.anthropicApiKey` |

Default to OpenAI. The client reasons at `LlmEffort.Medium` and never sends a
temperature; pass `effort = LlmEffort.High` only for a hard task the user
cares about more than latency. A model the user names that takes no
reasoning effort, such as `gpt-4.1-mini`, needs `effort = LlmEffort.ModelDefault`,
or the provider rejects every call. Gemini and other providers are not
supported: tell the user so and offer one of the two above.

Declare the provider's secret from `KnownSecrets` in `jvm/AppSecrets.scala`
(`secrets` skill): `val openAiKey = KnownSecrets.openAiKey`. The user binds
their own key under that name. A platform that hosts the app may provide the
key; its instructions say so.

## Declare the answer as a type

Describe what the model returns as case classes. The fields steer the
model: name them for their meaning. A field may be a `String`, an `Int`,
`Long`, `Double`, `Float` or `BigDecimal`, a `Boolean`, an `Option`, a `List`
(always required), a nested case class, or a parameterless `enum` (answered
as a case name). Any other field type, such as a `Vector`, a `Set`, an
`Instant` or a sealed trait, fails compilation: use a `List` or a `String`.

Every output field that names something the app already stores, such as a
topic, a category, a person, a product or a status, is a closed set, however
the request phrases it ("the topics to review", "the matching product"). Type
it with that entity, an opaque type or an `enum`, or a `List` of that type
when it names several. An `enum` closes itself; close any other type with
`LlmChoices` over the values this call may answer (this session's topics,
this order's products, this team's members), never a whole growing table:
each value becomes an enum entry in the schema, and providers cap its size,
so narrow a large set before the call. A `String` there lets the model invent
a name that matches nothing stored. Keep `String` for text the app shows and
never looks up, such as a statement or feedback.

The model can only answer one of the choices' labels, and the decoder hands
back the values themselves, so no lookup by name follows. The givens close
every field of that type, single or in a `List`, so `LlmChoices` over a
`String` or another type with a schema of its own fails compilation. Values
that share a label, such as two topics named "Frações", are offered as
"Frações" and "Frações (2)", and each label decodes to its own value. Derive
each output where the choices' givens are imported:

<!-- compile-check -->
```scala
// jvm/effects/exerciseWriter.scala
package app

import cats.data.NonEmptyList
import marcel.core.Effect
import marcel.effects.{PortFailure, ReadEffect}
import marcel.llm.{LlmChoices, LlmClient, LlmError, LlmOutput}

enum ExerciseLevel:
  case Easy, Medium, Hard

final case class DraftExercise(statement: String, level: ExerciseLevel, topic: StudyTopic)

final case class DraftExercises(exercises: List[DraftExercise])

final case class AnswerReview(feedback: String, reviewTopics: List[StudyTopic])

final class TopicOutputs(topics: NonEmptyList[StudyTopic]):
  private val choices = LlmChoices(topics)(_.name)
  import choices.given
  val exercises: LlmOutput[DraftExercises] = LlmOutput.derived[DraftExercises]
  val review: LlmOutput[AnswerReview] = LlmOutput.derived[AnswerReview]

trait ExerciseWriter:
  def write_!(topics: NonEmptyList[StudyTopic], count: Int)(using
      ReadEffect
  ): Either[PortFailure[LlmError], List[DraftExercise]]

  def review_!(topics: NonEmptyList[StudyTopic], exercise: String, answer: String)(using
      ReadEffect
  ): Either[PortFailure[LlmError], AnswerReview]

class ExerciseWriterLive(llm: LlmClient) extends ExerciseWriter derives Effect:

  final def prompt(topics: NonEmptyList[StudyTopic], count: Int): String =
    s"Write $count exercises for a study session on ${topics.toList.map(_.name).mkString(", ")}."

  def write_!(topics: NonEmptyList[StudyTopic], count: Int)(using
      ReadEffect
  ): Either[PortFailure[LlmError], List[DraftExercise]] =
    llm
      .generate("You write short school exercises.", prompt(topics, count))(using
        TopicOutputs(topics).exercises
      )
      .map(_.exercises)

  def review_!(topics: NonEmptyList[StudyTopic], exercise: String, answer: String)(using
      ReadEffect
  ): Either[PortFailure[LlmError], AnswerReview] =
    llm.generate(
      "You correct a student's answer and name the session topics the student should review.",
      s"Exercise: $exercise\nAnswer: $answer"
    )(using TopicOutputs(topics).review)
```

The prompt says what to write, never how to format it: the schema already
fixes the shape, so a prompt that asks for JSON, and code that parses the
answer as text, only add ways to fail. A type without runtime choices
derives its output once: `case class Verdict(...) derives LlmOutput`.

`NonEmptyList` makes the caller handle "no topics yet" before the call: an
empty closed set would leave the model nothing it may answer.

## A chat reply

A reply the person reads as is uses `complete`, with the stored messages as
history:

<!-- compile-check -->
```scala
// jvm/effects/chatLlm.scala
package app

import marcel.core.Effect
import marcel.effects.{PortFailure, ReadEffect}
import marcel.llm.{LlmClient, LlmError, LlmTurn}

trait ChatLlm:
  def complete_!(history: List[ChatMessage], userMsg: String)(using
      ReadEffect
  ): Either[PortFailure[LlmError], String]

class ChatLlmLive(llm: LlmClient) extends ChatLlm derives Effect:

  final def instructions: String =
    """You are a helpful assistant.
      |Format answers as Markdown: headings, **bold**, *italic*, lists, tables and code blocks.
      |Write math in LaTeX: $...$ inline and $$...$$ on lines of its own.""".stripMargin

  final def turns(history: List[ChatMessage]): List[LlmTurn] =
    history.map(message =>
      message.role match
        case ChatRole.User => LlmTurn.User(message.content)
        case ChatRole.Assistant => LlmTurn.Assistant(message.content)
    )

  def complete_!(history: List[ChatMessage], userMsg: String)(using
      ReadEffect
  ): Either[PortFailure[LlmError], String] =
    llm.complete(instructions, userMsg, turns(history))
```

Persist every turn as an entity; the conversation is the stored messages,
never state held in memory.

## Wire the port

Give each port its client in `CommandPorts`, the registry command handlers
receive. The client reads the key at each call, so an unbound secret is the
call's `LlmError.MissingApiKey`, not a crash at boot:

<!-- compile-check-skip: the fixture declares the app's one CommandPorts -->
```scala
// jvm/CommandPorts.scala
import marcel.llm.{LlmClient, LlmModel}

case class CommandPorts(
    exerciseWriter: ExerciseWriter = ExerciseWriterLive(
      LlmClient(LlmModel.OpenAi("gpt-6-luna"), AppSecrets.openAiKey)
    ),
    chatLlm: ChatLlm = ChatLlmLive(LlmClient(LlmModel.OpenAi("gpt-6-luna"), AppSecrets.openAiKey))
)
```

An LLM call is a read (`ReadEffect`) whatever it costs: its only purpose is
its answer, and a command retried after a conflict repeats it. The client
itself retries only a rate limit or a refused connection, which the provider
never processed, so one call bills at most one answer. When the answer need
not come back in this response, call it from an event handler
(`app-events`). When the person waits for the answer and a repeat costs too
much, call the same `ReadEffect` method from a tracked effect delivered
`ProviderIdempotent`, cap its attempts with `retryPolicy`, and emit it
`.awaited(timeout)` (`tracked-effect`). A timeout or provider error then
retries within that cap and ends `Failed`.

## Map failures to app errors

`LlmError` is the provider's definitive "no"; `NotSent` and `OutcomeUnknown`
mean a rate limit or an unavailable provider, worth another try. Map every
case, with no wildcard, so a new case fails compilation until someone decides
what the person sees:

<!-- compile-check -->
```scala
import cats.data.NonEmptyList
import marcel.llm.LlmError

object LlmRejections:
  def of(failure: PortFailure[LlmError]): OperationError = failure match
    case PortFailure.Known(LlmError.MissingApiKey | LlmError.InvalidApiKey) =>
      Errors.llmNotConfigured
    case PortFailure.Known(LlmError.Refused(_)) => Errors.llmDeclined
    case PortFailure.Known(LlmError.Rejected(code, _)) => Errors.llmRefused(code)
    case PortFailure.Known(LlmError.Truncated) => Errors.llmAnswerTooLong
    case unavailable @ (PortFailure.Known(LlmError.InvalidOutput(_, _)) |
        PortFailure.NotSent(_) | PortFailure.OutcomeUnknown(_) | PortFailure.KeyConflict(_)) =>
      Errors.llmUnavailable(s"LLM call failed: $unavailable")

// shared/repositories/StudyTopicRepository.scala
/** Root aggregate: StudyTopic. */
object StudyTopicRepository:
  def all(using db: Db): List[StudyTopic] = db.studyTopics.all

case class GenerateExercisesCommand() derives MarcelCodec

object GenerateExercisesCommand extends Authed[GenerateExercisesCommand]:
  def access = AccessRule.authenticated[Schema, GenerateExercisesCommand]
  def validate(args: GenerateExercisesCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: GenerateExercisesCommand, db: Db) = Nil

object GenerateExercisesHandler extends Handler(GenerateExercisesCommand):
  def handle(args: GenerateExercisesCommand, actor: User, ports: CommandPorts)(using
      db: Db
  ): Either[OperationError, List[EventDraft]] =
    for
      topics <- NonEmptyList.fromList(StudyTopicRepository.all).toRight(Errors.noStudyTopics)
      exercises <- ports.exerciseWriter.write_!(topics, 3).left.map(LlmRejections.of)
    yield exercises.map(exercise =>
      PracticeExercise
        .create(NewPracticeExercise(exercise.statement, exercise.topic.id))
        .draft
    )
```

`llmNotConfigured` asks an app admin to check the API key, `llmRefused`
carries the provider's code for support, and only `llmUnavailable` suggests
trying again; its `detail` keeps the failure for the logs. `Truncated` means the answer outgrew `maxOutputTokens` and
repeats on a retry, so `llmAnswerTooLong` asks for less at once; when an
ordinary request truncates, raise `maxOutputTokens` in `CommandPorts`. Each
sentence is a `Copy` definition (`i18n`).

## Test with a canned port

The fake extends the Live class and overrides only the `_!` method, so the
pure helpers still run. Bind it for scenarios in `test/AppPorts.scala`
(`.withPort[ChatLlm](FakeChatLlm)`, `tests` skill), or in a runtime test's
registry:

<!-- compile-check -->
```scala
// test/AssistantFakes.scala
package app

import cats.data.NonEmptyList
import marcel.effects.{PortFailure, ReadEffect}
import marcel.llm.{LlmClient, LlmError, LlmModel}

val testLlm = LlmClient(LlmModel.OpenAi("gpt-6-luna"), AppSecrets.openAiKey)

object FakeChatLlm extends ChatLlmLive(testLlm):
  override def complete_!(history: List[ChatMessage], userMsg: String)(using ReadEffect) =
    Right("behold")

class CannedExerciseWriter(
    drafts: Either[PortFailure[LlmError], List[DraftExercise]],
    review: Either[PortFailure[LlmError], AnswerReview]
) extends ExerciseWriterLive(testLlm):
  override def write_!(topics: NonEmptyList[StudyTopic], count: Int)(using ReadEffect) = drafts

  override def review_!(topics: NonEmptyList[StudyTopic], exercise: String, answer: String)(using
      ReadEffect
  ) = review
```

A refusal test binds a `CannedExerciseWriter` whose canned answer is
`Left(PortFailure.Known(LlmError.Truncated))` and asserts the rejection the person sees (`tests` skill, "Known errors").
Constructing an `LlmClient` sends nothing, so fakes need no key.

## Show the reply

A reply is Markdown with LaTeX math (`# Exercise`, `**bold**`,
`$\frac{5}{8}$`, tables). Render an assistant message with `Markdown`
from `marcel.ui`, never with `text(...)`, which shows the raw `**` and
`$`. Rendering happens on read, so a saved reply that kept its line breaks
renders fully; one saved with collapsed whitespace regains only inline
formatting and math.

<!-- compile-check-js -->
```scala
object ChatBubble:
  def apply[M](message: ChatMessage): Html[M] = message.role match
    case ChatRole.Assistant =>
      div(_class := "max-w-prose rounded-lg bg-muted px-4 py-3 text-body")(Markdown(message.content))
    case ChatRole.User =>
      div(
        _class := "ml-auto max-w-prose whitespace-pre-wrap rounded-lg bg-primary px-4 py-3 " +
          "text-body text-primary-foreground"
      )(text(message.content))
```

`Markdown` lexes with `marked` and typesets math with KaTeX, both
vendored by the app as the `js-integration` skill describes ("Where the
JavaScript comes from"). Copy each file unmodified from its npm package:

| App file | npm package, file | Licence, size |
|---|---|---|
| `web/assets/vendor/marked@18.1.3.umd.js` | `marked@18.1.3`, `lib/marked.umd.js` | MIT, 50 KB |
| `web/assets/vendor/katex@0.19.1.min.js` | `katex@0.19.1`, `dist/katex.min.js` | MIT, 273 KB |

Load both before `app.js` in `web/index.html`:

```html
<script src="/assets/vendor/marked@18.1.3.umd.js"></script>
<script src="/assets/vendor/katex@0.19.1.min.js"></script>
<script src="app.js"></script>
<script src="boot.js"></script>
```

KaTeX writes MathML, so neither its stylesheet nor its fonts are needed.
Without `marked` a reply shows as plain text with its line breaks;
without KaTeX each formula shows as its LaTeX source. Tell the user
what was added: name, version, licence, size.

## Keep to the boundary

- Pass the key as a `Secret` from `AppSecrets`, never through command
  arguments or events: both are persisted.
- Store the model's answer as events. Replay applies them and never calls
  the model again.
- Embeddings, tools and streaming are not in `LlmClient` yet; tell the
  user rather than adding another LLM library.
