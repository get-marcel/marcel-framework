---
name: "i18n"
description: "Use whenever you write text a PERSON reads — page copy, button labels, empty states, error messages, email subjects and bodies, enum labels, validation messages, write-constraint rejections. The app is authored entirely in ENGLISH and shown in Portuguese; this covers shared/Copy.scala (the one manifest), t/tn/fmt, Message, EnumCopy, typed copy for months and dates (param, DateFormat, YearMonth), wording that changes with a value, what the compiler refuses (a raw literal, mismatched placeholders, translated text as an argument, a definition you forgot to register, a t(...) in an object-level val), and how to translate what the app says in web/i18n/."
---

# i18n — every user-visible string declared once, in `shared/Copy.scala`

The app's code is **English**. What the user sees is **Portuguese**. Nothing in
between is written in code: you declare the English in one place, and write its
translation in one data file, `web/i18n/pt-BR.json`. `marcel build` refuses an app
with a text left untranslated.

Four rules and you are done:

1. Every sentence you AUTHOR is a definition in `shared/Copy.scala`, named
   after its sentence (see "Name a definition after its sentence"). Call sites
   name the definition; they never spell the sentence. The compiler refuses a
   raw literal at every framework entry point, and refuses `copy(...)` itself
   outside `app.Copy`, so there is no second way.
2. Dynamic content is an **argument**, and an argument carries **data**: a
   name, a number, a date, an amount. A sentence is translated whole, so
   wording that changes with a value is one `copy` per case, picked with
   `match` (see "Wording that changes with a value").
3. You write the Portuguese only in `web/i18n/pt-BR.json`, in the entries that
   `marcel i18n sync` creates (see "Translate what the app says"). (Data the app
   *stores* is not copy — see "Copy, and what is not copy".)
4. A number the sentence's wording changes with between 1 and many is a
   **count** ("3 tickets", "3 selected"): declare it as a `plural` and render
   it with `tn` (`Message.plural` on the server). Any other number, such as a
   **label** ("Chapter 3"), a limit or a measurement, is an ordinary argument.
   Where only a `copy` is accepted (a validation code), word the sentence so
   nothing agrees with the number: `copy("Too many guests. The limit is {max}.")`.

## The manifest

<!-- compile-check-skip: this is app.Copy itself, which the snippet fixture declares; it mirrors these calls -->
```scala
package app

import marcel.i18n.*

object Copy:
  val signIn = copy("Sign in")
  val helloName = copy("Hello, {name}!")
  val bookingCount = plural(one = "{n} booking", other = "{n} bookings")
  val openAction = copy("Open", context = "verb")   // "Open" the verb, not the status

  given bookingStatus: EnumCopy[BookingStatus] = enumCopy[BookingStatus]
  given currency: EnumCopy[Currency] =
    enumCopy[Currency].withLabels(Currency.BRL -> "Brazilian real", Currency.USD -> "US dollar")

  // Always the final declaration in this object.
  val definitions = CopyCatalog.complete[Schema](
    signIn,
    helloName,
    bookingCount,
    openAction,
    bookingStatus,
    currency
  )
```

`definitions` is what the app exposes and what `marcel i18n` reads out of the
built artifact. It is ALWAYS last, and it lists every definition exactly once —
the macro behind it says so, by name, when you forget one.

`web/i18n/pt-BR.json` carries the Portuguese: the messages and the enum labels.
`marcel i18n sync` writes its keys from `Copy.definitions`, and you write the
values. It is never a compile input, so changing only its values needs no compile
and no tests. `marcel dev` shows them once saved.

## Name a definition after its sentence

A call site shows only the name. A short or generic name is **ambiguous**: it
makes one specific sentence look reusable. `Copy.processing`, declared as
"Preparing payment…" for a payment notice, later became the busy label of a
"Request cancellation" button, which then told the person a payment was being
prepared.

Build the name from the sentence's own words, and be verbose on purpose. A
label keeps its **verb** and the **object** the verb acts on, qualifiers
included. An error or a notice keeps what it is about and what it says about
it.

| Sentence | Name | Ambiguous name |
| --- | --- | --- |
| "Preparing payment…" | `preparingPayment` | `processing`: another verb, no object |
| "Save product" | `saveProduct` | `save`: no object |
| "Cancel editing" | `cancelEditing` | `cancel`: no object |
| "Open Stripe test checkout" | `openStripeTestCheckout` | `checkout`: no verb, no qualifier |
| "This record is unavailable." | `recordUnavailable` | `missing`: none of the sentence's words |

A `{placeholder}` stays out of the name unless the sentence has only one
other word: `slotTaken` for "The {time} slot is already taken.", `helloName`
for "Hello, {name}!". Copy of several sentences takes its name from the
first: `tooManyGuests` for "Too many guests. The limit is {max}.".

The name is right when someone reading only the call site, with `Copy.scala`
closed, can tell what the person will read.

Before reusing a definition, read its sentence in `Copy.scala`. Reuse it only
where that sentence is exactly what the new place should say. When in doubt,
declare a new definition with the sentence that place needs; a sentence
identical to an existing one is a reuse, because two definitions cannot share
one sentence. Declaring more definitions than needed is the better error: an
extra sentence costs a line, and a wrong reuse confuses the person.

## The entry points

Client (Tyrian views, `js/`):

<!-- compile-check-skip: the Scala.js check sees only the skeleton's Copy, which lacks these definitions -->
```scala
import marcel.i18n.{fmt, t, tn}
import app.Copy.given                     // brings the EnumCopy instances into scope

h1(text(t(Copy.bookAnAppointment)))
p(text(t(Copy.helloName, "name" -> customer.name.value)))
p(text(tn(bookings.size, Copy.bookingCount)))
span(text(t(booking.status)))             // an enum value, via EnumCopy
span(text(fmt.money(service.priceCents.value, "BRL"))) // "R$ 60,00"
span(text(fmt.dateTime(booking.startAt)))
```

Server (handlers, `shared/Errors.scala`, effects); a definition with arguments
goes in a `Message`:

<!-- compile-check -->
```scala
import marcel.i18n.{Arg, Message}

object BookingErrors:
  val slotTaken: OperationError =
    OperationError.Field("startAt", RuleErrors.SlotTaken, Copy.slotTaken)
  val shopClosed: OperationError = OperationError.Form(RuleErrors.ShopClosed, Copy.shopClosed)

  def slotTakenAt(startAt: Instant): OperationError =
    OperationError.Field(
      "startAt",
      RuleErrors.SlotTaken,
      Message(Copy.slotTakenAt, "time" -> Arg.Instant(startAt))
    )
```

A count is `Message.plural(n, Copy.bookingCount)`; in an email,
`ctx.i18n.default.plural(n, Copy.bookingCount)`.

Everywhere else the framework asks for a sentence, the same rule holds:

| Where | How it reads |
| --- | --- |
| Access rules | `AccessRule.deny(FrameworkErrors.Forbidden, Copy.onlyOwnerCanCancel)` |
| Invariants | `Invariant.row[Booking](Copy.roomAlreadyBooked)(...)` |
| Invariant `count` and `sum` | `.message(violation => Message(Copy.tableIsFull, "capacity" -> violation.limit, …))` |
| Invariant `noOverlap` | `.message(Copy.roomAlreadyBooked)` |
| Lookups | `db.bookings.findOrReject(id, "BOOKING_NOT_FOUND", Copy.bookingNotFound)` |
| Validation codes | `ValidationCode.custom("TOO_MANY_GUESTS", Copy.tooManyGuests)` |
| Write constraints | `WriteConstraint.reject(Copy.professionalDoesNotPerform)` |
| Dates, money and numbers in a view | `fmt.*`, never a hand-rolled `dd/MM/yyyy` or `R$` |
| Toasts and page errors | `ToastIntent.*(t(Copy.x))`, `PageEffect.Error(t(Copy.x))`, which take a `String` |
| An amount in a server sentence | a placeholder filled with `Arg.Money(cents, currency)`, in the amount's own currency code; the build checks none of this |
| Emails | `ctx.i18n.default(Copy.bookingConfirmed, "when" -> req.startAt)` |

A write constraint's check returns `WriteConstraint.reject(Copy.x)`,
`WriteConstraint.rejectFirst(violations)(violation => Message(Copy.x, "limit" -> violation.limit, …))`,
`WriteConstraint.rejectWhen(condition)(Message(Copy.x))`,
`WriteConstraint.rejectUnless(condition)(Message(Copy.x))` or
`WriteConstraint.accept` — never a bare `Some(...)`.

A validation code whose sentence takes arguments captures them through the
code, checked against the definition's placeholders:

<!-- compile-check-skip: copy(...) compiles only inside app.Copy -->
```scala
val tooManyGuests = copy("Too many guests. The limit is {max}.")   // in Copy
val TooManyGuests = ValidationCode.custom("TOO_MANY_GUESTS", Copy.tooManyGuests)

Validate[CreateBookingCommand]
  .field(_.guests)
  .satisfies(TooManyGuests, guests => TooManyGuests.args("max" -> 10))(_.value <= 10)
```

## Months and dates in a sentence: typed copy

A sentence that shows a calendar month (`YearMonth`) or a date in a chosen
format declares its placeholders with types, and is called like a function.
The month renders in the reader's language and word order: `novembro de
2026` in Portuguese, `November 2026` in English. Never pass `fmt.month(...)`,
a month name or a hand-built `"11/2026"` into a placeholder.

<!-- compile-check-skip: copy(...) compiles only inside app.Copy -->
```scala
import java.time.YearMonth

val reviewMonth = copy("Review: {period}", "period" -> param[YearMonth](DateFormat.MonthYear))
val subjectReview = copy(
  "Review {subject} in {period}",
  "subject" -> param[String],
  "period" -> param[YearMonth](DateFormat.MonthYear)
)
```

Arguments go by position, in the order the parameters are declared, whatever
order a translation uses. The declared format is the default; `Arg(value,
format)` in the same position overrides it. `.message(...)` builds the same
sentence as a `Message` for a server error, an event or later rendering, and
keeps the format:

<!-- compile-check -->
```scala
import java.time.YearMonth
import marcel.i18n.{Arg, DateFormat, Message, Messages, Translated}

object ReviewCopy:
  // In a browser view the installed catalog is the given `Messages`:
  // `text(Copy.reviewMonth(month))`. Server code binds its own.
  def heading(month: YearMonth)(using Messages): Translated =
    Copy.reviewMonth(month)                                        // "Review: November 2026"

  def shortHeading(subject: String, month: YearMonth)(using Messages): Translated =
    Copy.subjectReview(subject, Arg(month, DateFormat.ShortMonthYear)) // "… in Nov 2026"

  def reviewError(subject: String, month: YearMonth): OperationError =
    OperationError.Form("REVIEW_CLOSED", Copy.subjectReview.message(subject, month))
```

| Format | pt-BR | en | Values |
| --- | --- | --- | --- |
| `DateFormat.MonthYear` | `novembro de 2026` | `November 2026` | `YearMonth`, `LocalDate` |
| `DateFormat.ShortMonthYear` | `nov de 2026` | `Nov 2026` | `YearMonth`, `LocalDate` |
| `DateFormat.Date` | `20/11/2026` | `Nov 20, 2026` | `LocalDate` |

`param[LocalDate]` defaults to `DateFormat.Date` and accepts the three
formats in the table. `param[YearMonth]` defaults to `DateFormat.MonthYear`.
String, number and `Instant` parameters take no format.
The compiler refuses a value of the wrong type, a format the value cannot
show (`DateFormat.Date` for a `YearMonth`), translated text, and a declared
parameter set that differs from the sentence's placeholders. A browser call in
a field evaluated at construction is refused like `t`.

## Wording that changes with a value

The words around a placeholder agree with what fills it: Portuguese contracts
"de" + "o" into "do". A word translated on its own fits only some of the
sentences it is put into, so an enum label reused inside two sentences once
read "abaixo de o limite". Declare each wording as its own sentence and pick
it with `match`; a new case is then a compile error at every `match` that
misses it.

<!-- compile-check-skip: copy(...) compiles only inside app.Copy -->
```scala
val temperatureAlertAboveLimit =
  copy("Temperature alert for {city}: {temperature}, above the limit of {limit}.")
val temperatureAlertBelowLimit =
  copy("Temperature alert for {city}: {temperature}, below the limit of {limit}.")
```

<!-- compile-check -->
```scala
import marcel.i18n.Message

def alertWarning(
    city: String,
    temperature: BigDecimal,
    comparison: TemperatureComparison,
    limit: BigDecimal
): Message =
  comparison match
    case TemperatureComparison.Above =>
      Message(
        Copy.temperatureAlertAboveLimit,
        "city" -> city,
        "temperature" -> temperature,
        "limit" -> limit
      )
    case TemperatureComparison.Below =>
      Message(
        Copy.temperatureAlertBelowLimit,
        "city" -> city,
        "temperature" -> temperature,
        "limit" -> limit
      )
```

A view writes the same `match` around `t(...)`. A label beside a value is
two copies in two elements, `span(text(t(Copy.statusLabel)))` then
`span(text(t(ticket.status)))`, not one sentence `"Status: {status}"` with a
word inside it.

The compiler tells translated text from data by its declared type: `t`, `tn`,
`Messages`, enum labels and `fmt`'s weekday and month names return
`Translated`. A helper that returns translated text declares `Translated` too,
imported from `marcel.i18n`:

<!-- compile-check-js -->
```scala
import marcel.i18n.{Translated, t}

object WelcomeHeading:
  def title: Translated = t(Copy.welcome)
```

## Copy, and what is not copy

This skill is about **copy**: a literal a person reads as part of the
app's interface — a label, a button, a heading, an empty state, an error
sentence, an email subject. Copy is declared in `Copy` and rendered through
`t` / `tn` / `Message`.

A literal that becomes the **field value of a row the app writes** is data, not
copy: seed content, demo fixtures, example records. It stays in the app's own
language — Portuguese included — and never goes through the catalog. A
translated value written into the log would persist one locale's rendering of a
value the app owns, and the log is locale-independent.

<!-- compile-check -->
```scala
// data — the row's own value, in the app's language
def seedKitchenProject: EventDraft = Project.create(NewProject("Reforma da cozinha")).draft

// copy — read as interface, so it is a definition
val projectNameMissing: OperationError =
  OperationError.Field("name", "NAME_REQUIRED", Copy.projectNameRequired)
```

## Enums

Every enum whose cases reach the UI gets an `EnumCopy` in `Copy`. The English
label is the humanised case name unless you override it — and the label you
write is exactly what you translate from and what English falls back to.

<!-- compile-check -->
```scala
enum BookingStatus derives EnumCodec:      // "Pending", "Awaiting payment", …
  case Pending, AwaitingPayment, Confirmed
```

and in `Copy`, as the manifest above shows:
`given bookingStatus: EnumCopy[BookingStatus] = enumCopy[BookingStatus]`.

`Select.forEnum` (whose options come from the typeclass),
`FormUi.enumChoices` in command forms and `t(value)` all render the translated
label from there. Never label options
by hand (`SelectOption(Status.Confirmed, "Confirmado")`) — that is what this is
for. An enum your **schema stores** and `Copy` does not declare is a compile
error at `CopyCatalog.complete[Schema](...)`.

## The contract is English too

`.studio/app-contract.json` ContractText — `title`, `description`, `precondition`,
`postcondition`, access rationale, rule and diagram prose — is **English**. Its
Portuguese lives in the ContractTranslation `.studio/app-contract.pt-BR.json`.
The app never reads that file: it is for a platform that shows the contract, so
leave it alone unless your instructions or an error of `marcel contract validate` ask for it. Managed
`marcel-contract:start/end` comment blocks are English as well; never edit them
by hand.

## What the compiler refuses

These are build errors, at the call site, with the reason spelled out:

- **A raw English literal.** There is no overload that takes one. Declare it in
  `Copy` and pass the definition.
- **A `copy(...)` / `plural(...)` / `withLabels(...)` written anywhere but
  `app.Copy`.** `t(copy("Sign in"))` in a page would be a sentence the manifest
  never carries, so nothing asks for its translation and the page renders
  English in every locale. The declaration belongs in `shared/Copy.scala`; the
  page names it.
- **A source that is not a literal.** `copy(status.label)` cannot become a
  catalog key. Put the dynamic part in a `{placeholder}`.
- **Placeholders that do not match the arguments.** `t(Copy.helloName)` with no
  `name` argument, and `t(Copy.signIn, "name" -> x)` with an argument the
  definition never names: both rejected, naming the placeholder.
- **An argument name that is not a literal.** Write `"name" -> x`.
- **Translated text as an argument.** A `Translated` value, or text computed
  from one (`.toLowerCase`, interpolation, `mkString`), in a placeholder,
  `Arg.Text` or `Arg.from`. Declare one `copy` per case and pick it with
  `match`. A helper declared `String` hides its translated result from this
  check, so declare it `Translated` (see "Wording that changes with a value").
- **A plural whose two forms declare different placeholders.** One entry
  translates both.
- **A definition you declared and did not register**, one registered twice, one
  that is not a `val`, or a `definitions` that is not the object's last member.
- **Anything in `Copy` that is not a definition** — a `def`, a `var`, a
  `lazy val`, a helper `val`, a nested object. The object is the manifest and
  nothing else: everything in it is registered, read out of the packaged app,
  and evaluated the moment anything touches it.
- **An override that is not a case written out.** `withLabels(alias -> "…")`
  keys the label by the name of the expression, not of the case.
- **Two definitions that produce the same catalog entry.** If the same English
  means two things, give one of them a `context`.
- **A `t` / `tn` / `fmt` in a field evaluated at construction.**
  `object Page { val title = t(Copy.x) }` reads the catalog before the shell
  installs it, so the text freezes as English while every `def` beside it
  renders Portuguese. `lazy val` freezes at the first render instead. Use
  `def`. A lambda or a local `def` inside the field is fine.

## Translate what the app says

You translate the app, after its texts are final and before `marcel build`:

1. With `marcel dev` running, run `marcel i18n sync`. It gives every definition an
   entry in `web/i18n/pt-BR.json`, empties the entries whose English changed,
   removes the ones nothing uses, and lists what is left to translate.
2. Write each translation in that file. It is yours to edit.
3. Run `marcel dev status`. It lists what `marcel build` would still refuse.

An empty entry has the shape its translation needs:

```json
{
  "locale": "pt-BR",
  "messages": {
    "Hello, {name}!": null,
    "{n} booking": { "one": null, "other": null }
  },
  "enums": { "BookingStatus": { "AwaitingPayment": "" } },
  "sourceTexts": {
    "plurals": { "{n} booking": "{n} bookings" },
    "enums": { "BookingStatus": { "AwaitingPayment": "Awaiting payment" } }
  }
}
```

and translated:

```json
{
  "locale": "pt-BR",
  "messages": {
    "Hello, {name}!": "Olá, {name}!",
    "{n} booking": { "one": "{n} agendamento", "other": "{n} agendamentos" }
  },
  "enums": { "BookingStatus": { "AwaitingPayment": "Aguardando pagamento" } },
  "sourceTexts": {
    "plurals": { "{n} booking": "{n} bookings" },
    "enums": { "BookingStatus": { "AwaitingPayment": "Awaiting payment" } }
  }
}
```

- **Translate for the reader, not word by word.** Use the words a person in that
  language expects in an app, and the same word for the same thing everywhere:
  the entity titles come first, and the rest follows them.
- **Keep every `{placeholder}`** as it is, wherever the sentence needs it. A plural
  may drop `{n}`. A plural may also have a `"zero"` form.
- **A key such as `verb|Open` has a context.** Translate `Open` as that context
  means it, and leave the context out.
- **Wording the user dictated goes in word for word.** `sync` keeps it while the
  English stays the same.
- **Do not add, rename or remove a key, and do not touch `sourceTexts`.** Declare
  the text in `Copy` and run `sync`: the key is the English source, and
  `sourceTexts` records the English that a key does not show.
- **Do not copy the English into a value** to get past the build. Nothing catches
  that. A text that is the same in both languages, such as a name, is fine.
- **Rewording an English sentence asks for its translation again.** Changed English
  may mean changed meaning. The same goes for an enum label and a plural: `sync`
  empties their entry, so write the new translation after it.

The languages are the ones `AppMain` declares in `locales`, and English needs no
file. An app shown only in English has nothing to translate.

`marcel i18n check` reports the same findings and writes nothing. Without
`marcel dev`, both commands take `--jar PATH`, a packaged app. The errors, all of
which stop `marcel build`:

| Code | The entry |
| --- | --- |
| `I18N_MISSING` | is not in the file |
| `I18N_PENDING` | has no translation yet |
| `I18N_STALE` | was translated from an English text that changed |
| `I18N_SHAPE_MISMATCH` | is a plural translated as one text, or the reverse |
| `I18N_PLACEHOLDER_MISMATCH` | has other `{placeholders}` than the definition |

`I18N_FILE_INVALID` is a file that does not decode: correct the JSON by hand,
because `sync` does not replace it. `I18N_AUTH_COPY_UNKNOWN` is an auth-page
override that names a copy id `Copy.definitions` lacks. `I18N_ORPHAN`, an entry
nothing uses, is only a warning.

## Tests

The app build's test step sets `MARCEL_LOCALE=en`, so an app that a spec starts
through `AppRunner` shows the copy you wrote, never a translation you have not
seen. Assert `t(Copy.bookAnAppointment)`, not `"Agendar horário"`.
