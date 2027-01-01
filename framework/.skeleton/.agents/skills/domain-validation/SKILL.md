---
name: "domain-validation"
description: "Use when choosing field types, validating input, or deciding where a rule belongs (primitive, MarcelValidator, validate, WriteConstraint, invariant). Covers NonEmptyString, Email, MoneyCents and the other primitives, value objects, and ValidationCode."
---

# domain-validation: typed first

Do not default to raw `String` / `Int` when the domain already tells
you the invariant. Prefer Marcel primitives:

<!-- compile-check -->
```scala
case class Product(
    id: RefTo[Product],
    createdAt: Instant,
    updatedAt: Instant,
    name: NonEmptyString,
    slug: Slug,
    website: Option[UrlString],
    supportPhone: Option[PhoneNumber],
    title: MaxLengthString[80],
    rating: BoundedInt[1, 5],
    price: MoneyCents["USD"]
) extends Entity[Product]
    derives MarcelCodec, MarcelEntity
```

Available primitives today: `NonEmptyString`, `Email`, `UrlString`,
`Slug`, `PhoneNumber`, `HexColor`, `MinLengthString[N]`, `MaxLengthString[N]`,
`LengthString[Min, Max]`, `PositiveInt`,
`NonNegativeInt`, `PositiveLong`, `NonNegativeLong`,
`BoundedInt[min, max]`, `MoneyCents["USD"]` (or another currency code).
They decode/validate at the boundary, export `fieldConstraints` to the
schema, and are reused by frontend forms.

**Most primitives check; canonical primitives also rewrite.** For ordinary validated strings,
`parse` hands the value back exactly as given — `NonEmptyString.parse(" ab ")` is `Right(" ab ")`,
and length bounds count the raw value. What every presence-carrying
string type rejects is a whitespace-only value (`NonEmptyString`,
`MinLengthString[N≥1]`, `LengthString[Min≥1, _]`): `"   "` is an
unfilled field, not a 3-character name. Trimming is the input layer's
job and Marcel forms already do it — `SchemaForm.coerce` trims every
submitted field, so a form that sends `"   "` for a required field gets
`REQUIRED_FIELD_MISSING`. When you parse a raw string yourself (a page
model, an external payload), trim it explicitly first. The exceptions are the primitives whose
whole point is a canonical form: `Email` (trims + lowercases), `UrlString` (trims), `Slug`,
`PhoneNumber`, and `HexColor`. `PhoneNumber` removes separators such as spaces, dashes, dots, parentheses, and
slashes while preserving an optional leading `+`, so `PhoneNumber.parse("(11) 98765-4321")` stores
the same value as `PhoneNumber.parse("11987654321")`. `HexColor` accepts exactly `#` followed by
six ASCII hex digits and lowercases them without trimming: `HexColor.parse("#Aa00FF")` stores
`#aa00ff`; surrounding whitespace is invalid.

**Name the domain's nouns — value objects.** When several fields travel
together as one noun of the domain (a slot, a score, a period), define
ONE shared `case class` for it, named by the domain's own word, and
reuse that exact type everywhere the noun appears: repository return,
query result, command arg, page rendering. (Entity fields are the
exception: persist the VO's fields flattened into the entity — a nested
case class falls through to opaque JSON storage.) Never re-declare the
shape ad-hoc per use case, and never name it after a use case
(`XResult`, `XPayload`) when it is a domain word. Domain primitives
cover one-field nouns; a multi-field noun deserves the same treatment.
Not every noun is an entity: a concept the app *computes* from existing
state (current availability, a computed total, an eligible option) is
returned by a repository method, not stored as a Schema entry.

Use `MarcelValidator` for object-level invariants that depend on more
than one field:

<!-- compile-check -->
```scala
case class CreateBookingCommand(
    room: String,
    period: DateTimeInterval,
    guests: PositiveInt,
    highChairs: NonNegativeInt
) derives MarcelCodec

object CreateBookingCommand extends Authed[CreateBookingCommand]:
  def access = AccessRule.authenticated[Schema, CreateBookingCommand]

  given MarcelValidator[CreateBookingCommand] =
    MarcelValidator.rules(
      Validate[CreateBookingCommand]
        .form(ValidationCode.custom("HIGH_CHAIRS_EXCEED_GUESTS", Copy.moreHighChairsThanGuests))(
          args => args.highChairs.value <= args.guests.value
        )
    )

  def validate(args: CreateBookingCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: CreateBookingCommand, db: Db) =
    List(
      Booking
        .create(
          NewBooking(args.room, args.period, args.guests, args.highChairs, BookingStatus.Confirmed)
        )
        .draft
    )
```

Its `optimisticHint` mirrors the handler's events, so the booking shows
instantly.

Keep `CommandSpec.access` for permission checks. The runtime turns it
into `CommandSpec.authorize(args, actor, db, authContext)`, runs it after args
validation and before the handler, and persists denials as
`CommandRejected`. Keep `CommandSpec.validate(args, db, clock)` for
command-local argument checks against current state and client fail-fast UX. A rule that allows an
action only inside a time window, while the row's state does not change when time passes ("an
outcome is recorded only after the appointment's end time"), goes in `validate` and reads
`clock.now_!()`: on the server that is the instant `handle` reads from `ports.clock`, in the browser
the device's time, so the server's instant decides. A rule where the row's state changes when time
passes ("a reservation expires after 15 minutes") is a temporal rule (`temporal-rules` skill). A
mutation-time rule
that migrations/jobs/events must not bypass belongs in a JVM `WriteConstraint`, registered through
`AppMain.writeConstraints`; intentionally keep a shared `validate` copy when forms or optimistic
dispatch need the same early feedback. Use a declared invariant (`shared/Invariants.scala`) only
for a timeless property that must also hold after replay/at boot. Status-transition legality belongs
in the entity workflow. All three writer mechanisms cover paths `validate` never sees. Field/local
object validation belongs in primitives and `MarcelValidator`. The root Service remains the
canonical implementation path even when the writer supplies the non-bypassable safety floor.

`validate` is enforced server-side, not just in the optimistic client:
the runtime pipeline is args `MarcelValidator` → `access` →
`validate(args, db, clock)` → `handle`, all against the same state
snapshot the handler sees — and the commit only lands if nothing the
pipeline read changed in the meantime (the runtime re-runs the whole
pipeline against fresh state otherwise). A rule written once in the spec rejects a direct
POST exactly like it rejects the optimistic dispatch — there is no
bypass, and you never need to re-check it in the handler body or wrap
handlers to re-run it.

Validation errors use `ValidationCode`, not raw strings. Prefer built-in
codes such as `ValidationCode.MustBeNonEmpty`,
`ValidationCode.MustBePositive`, `ValidationCode.InvalidEmail`, and use
`ValidationCode.custom("APP_SPECIFIC_CODE", Copy.appSpecificReason)` only
for domain-specific codes — the second argument is the sentence a person
reads, declared in `shared/Copy.scala`; there is no one-argument form and
no overload taking an English literal. Raw strings in `ValidationError`
and `Validate` helpers should fail compile.
