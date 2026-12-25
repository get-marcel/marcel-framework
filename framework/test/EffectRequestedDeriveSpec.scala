package marcel.test

import java.time.Instant

import io.circe.{Decoder, Encoder, Json}
import marcel.codec.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.events.*
import marcel.jobs.*
import munit.FunSuite

/** Covers explicit `EffectRequested` metadata derivation: case-class shape recognition, ref-field
  * extraction (single / Option / List), effectType naming, codec round-trip. The shape contract
  * here is what every async effect intent in apps depends on — break it and every effect-handler
  * app breaks on boot.
  */
class EffectRequestedDeriveSpec extends FunSuite:

  // Test fixture: a marker dummy entity so RefTo[User] resolves. We don't need the entity to
  // be projected — only its `RefTo[?]` type used as a field.
  case class TestUser(
      id: RefTo[TestUser],
      createdAt: Instant,
      updatedAt: Instant,
      email: String
  ) extends Entity[TestUser] derives MarcelCodec, MarcelEntity

  case class TestAccount(
      id: RefTo[TestAccount],
      createdAt: Instant,
      updatedAt: Instant
  ) extends Entity[TestAccount] derives MarcelCodec, MarcelEntity

  // Single RefTo field
  case class SingleRefRequested(user: RefTo[TestUser], lang: String)
      extends EffectRequested[TestRefusal] derives MarcelCodec
  given EffectRequestedMeta[SingleRefRequested] =
    EffectRequested.captured[SingleRefRequested](EffectDeliveryMode.ProviderIdempotent)

  // Optional RefTo
  case class OptionRefRequested(
      user: RefTo[TestUser],
      account: Option[RefTo[TestAccount]]
  ) extends EffectRequested[TestRefusal] derives MarcelCodec
  given EffectRequestedMeta[OptionRefRequested] =
    EffectRequested.captured[OptionRefRequested](EffectDeliveryMode.ProviderIdempotent)

  // List of RefTo (heterogeneous case: actually mono-target here; the framework just emits each)
  case class ListRefRequested(recipients: List[RefTo[TestUser]], subject: String)
      extends EffectRequested[TestRefusal] derives MarcelCodec
  given EffectRequestedMeta[ListRefRequested] =
    EffectRequested.captured[ListRefRequested](EffectDeliveryMode.ProviderIdempotent)

  // No refs at all — context should be empty
  case class NoRefRequested(payload: String) extends EffectRequested[TestRefusal]
      derives MarcelCodec
  given EffectRequestedMeta[NoRefRequested] =
    EffectRequested.captured[NoRefRequested](EffectDeliveryMode.ProviderIdempotent)

  case class CustomEncodedEffect(
      user: RefTo[TestUser],
      account: Option[RefTo[TestAccount]],
      recipients: List[RefTo[TestUser]]
  ) extends EffectRequested[TestRefusal] derives Decoder
  given Encoder[CustomEncodedEffect] = Encoder.instance(_ => Json.obj("wire" -> Json.True))
  given EffectRequestedMeta[CustomEncodedEffect] =
    EffectRequested.captured[CustomEncodedEffect](EffectDeliveryMode.ProviderIdempotent)

  case class CustomEncodedJob(user: RefTo[TestUser]) extends JobRequested derives Decoder
  given Encoder[CustomEncodedJob] = Encoder.instance(_ => Json.fromString("custom-job"))
  given JobRequestedMeta[CustomEncodedJob] = JobRequested.captured[CustomEncodedJob]

  case class CustomEncodedEvent(account: Option[RefTo[TestAccount]]) extends AppEvent
      derives Decoder
  given Encoder[CustomEncodedEvent] = Encoder.instance(_ => Json.arr())
  given AppEventMeta[CustomEncodedEvent] = AppEvent.derived[CustomEncodedEvent]

  type UserRef = RefTo[TestUser]
  type UserRefs = List[UserRef]
  type OptionalUserRefs = Option[UserRefs]

  case class AliasedEffect(user: UserRef, recipients: OptionalUserRefs)
      extends EffectRequested[TestRefusal] derives MarcelCodec
  given EffectRequestedMeta[AliasedEffect] =
    EffectRequested.captured[AliasedEffect](EffectDeliveryMode.ProviderIdempotent)

  case class AliasedJob(recipients: OptionalUserRefs) extends JobRequested derives MarcelCodec
  given JobRequestedMeta[AliasedJob] = JobRequested.captured[AliasedJob]

  case class AliasedEvent(user: UserRef) extends AppEvent derives MarcelCodec
  given AppEventMeta[AliasedEvent] = AppEvent.derived[AliasedEvent]

  test("effectType is the simple class name of the case class"):
    assertEquals(summon[EffectRequestedMeta[SingleRefRequested]].effectType, "SingleRefRequested")
    assertEquals(summon[EffectRequestedMeta[NoRefRequested]].effectType, "NoRefRequested")

  test("extractContext picks up a single RefTo[X] field"):
    val meta = summon[EffectRequestedMeta[SingleRefRequested]]
    val e = SingleRefRequested(RefTo[TestUser]("u-1"), "pt-BR")
    assertEquals(meta.extractContext(e), List(Ref("u-1")))

  test("extractContext picks up Some-side of Option[RefTo[X]] and skips None"):
    val meta = summon[EffectRequestedMeta[OptionRefRequested]]
    val both =
      OptionRefRequested(RefTo[TestUser]("u-1"), Some(RefTo[TestAccount]("a-1")))
    assertEquals(meta.extractContext(both), List(Ref("u-1"), Ref("a-1")))

    val justOne = OptionRefRequested(RefTo[TestUser]("u-1"), None)
    assertEquals(meta.extractContext(justOne), List(Ref("u-1")))

  test("extractContext flattens List[RefTo[X]] in order"):
    val meta = summon[EffectRequestedMeta[ListRefRequested]]
    val e = ListRefRequested(
      List(RefTo[TestUser]("u-1"), RefTo[TestUser]("u-2"), RefTo[TestUser]("u-3")),
      "hello"
    )
    assertEquals(meta.extractContext(e), List(Ref("u-1"), Ref("u-2"), Ref("u-3")))

    val empty = ListRefRequested(Nil, "hi")
    assertEquals(meta.extractContext(empty), Nil)

  test("extractContext is empty when no RefTo fields exist"):
    val meta = summon[EffectRequestedMeta[NoRefRequested]]
    val e = NoRefRequested("blob")
    assertEquals(meta.extractContext(e), Nil)

  test("encoder + decoder round-trip preserves the case class"):
    val meta = summon[EffectRequestedMeta[SingleRefRequested]]
    val e = SingleRefRequested(RefTo[TestUser]("u-99"), "en-US")
    val json = meta.encoder(e)
    val back = meta.decoder.decodeJson(json)
    assertEquals(back, Right(e))

  test("typed context extraction is independent of effect, job, and event wire encodings"):
    val effect = CustomEncodedEffect(
      RefTo[TestUser]("u-1"),
      Some(RefTo[TestAccount]("a-1")),
      List(RefTo[TestUser]("u-2"), RefTo[TestUser]("u-3"))
    )
    assertEquals(
      summon[EffectRequestedMeta[CustomEncodedEffect]].extractContext(effect),
      List(Ref("u-1"), Ref("a-1"), Ref("u-2"), Ref("u-3"))
    )
    assertEquals(
      summon[JobRequestedMeta[CustomEncodedJob]]
        .extractContext(CustomEncodedJob(RefTo[TestUser]("u-4"))),
      List(Ref("u-4"))
    )
    assertEquals(
      summon[AppEventMeta[CustomEncodedEvent]]
        .extractContext(CustomEncodedEvent(Some(RefTo[TestAccount]("a-2")))),
      List(Ref("a-2"))
    )

  test("typed context extraction preserves aliases and optional reference lists"):
    val first = RefTo[TestUser]("u-1")
    val second = RefTo[TestUser]("u-2")
    assertEquals(
      summon[EffectRequestedMeta[AliasedEffect]]
        .extractContext(AliasedEffect(first, Some(List(second)))),
      List(Ref("u-1"), Ref("u-2"))
    )
    assertEquals(
      summon[JobRequestedMeta[AliasedJob]].extractContext(AliasedJob(Some(List(first, second)))),
      List(Ref("u-1"), Ref("u-2"))
    )
    assertEquals(
      summon[AppEventMeta[AliasedEvent]].extractContext(AliasedEvent(first)),
      List(Ref("u-1"))
    )

  test("an effect's known error must be a closed type with a codec"):
    val expectations = List(
      "String" -> "`String` is a library type",
      "Json" -> "`Json` is a library type",
      "Int" -> "`Int` is a library type",
      "OpenRefusal" -> "is not closed",
      "UncodedRefusal" -> "has no codec"
    )
    val errors = List(
      scala.compiletime.testing.typeCheckErrors("""
        case class Rejected(note: String) extends EffectRequested[String] derives MarcelCodec
        given EffectRequestedMeta[Rejected] =
          EffectRequested.captured[Rejected](EffectDeliveryMode.ProviderIdempotent)
      """),
      scala.compiletime.testing.typeCheckErrors("""
        case class Rejected(note: String) extends EffectRequested[io.circe.Json] derives MarcelCodec
        given EffectRequestedMeta[Rejected] =
          EffectRequested.captured[Rejected](EffectDeliveryMode.ProviderIdempotent)
      """),
      scala.compiletime.testing.typeCheckErrors("""
        case class Rejected(note: String) extends EffectRequested[Int] derives MarcelCodec
        given EffectRequestedMeta[Rejected] =
          EffectRequested.captured[Rejected](EffectDeliveryMode.ProviderIdempotent)
      """),
      scala.compiletime.testing.typeCheckErrors("""
        case class OpenRefusal(code: String) derives MarcelCodec
        case class Rejected(note: String) extends EffectRequested[OpenRefusal] derives MarcelCodec
        given EffectRequestedMeta[Rejected] =
          EffectRequested.captured[Rejected](EffectDeliveryMode.ProviderIdempotent)
      """),
      scala.compiletime.testing.typeCheckErrors("""
        enum UncodedRefusal:
          case Gone
        case class Rejected(note: String) extends EffectRequested[UncodedRefusal]
            derives MarcelCodec
        given EffectRequestedMeta[Rejected] =
          EffectRequested.captured[Rejected](EffectDeliveryMode.ProviderIdempotent)
      """)
    )
    expectations.zip(errors).foreach { case ((declared, reason), found) =>
      val message = found.map(_.message).mkString("\n")
      assert(message.contains(reason), s"$declared: $message")
      assert(message.contains("derives MarcelCodec"), s"$declared lacks the fix: $message")
    }

  test("an effect with no known errors declares Nothing"):
    case class Quiet(note: String) extends EffectRequested[Nothing] derives MarcelCodec
    val meta = EffectRequested.captured[Quiet](EffectDeliveryMode.ProviderIdempotent)
    assertEquals(meta.effectType, "Quiet")
