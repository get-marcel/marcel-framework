package marcel.test

import io.circe.{Codec, Decoder, Encoder}
import marcel.codec.*
import marcel.core.*
import marcel.policy.*
import marcel.read.*
import marcel.values.*
import marcel.effects.{Clock, PresenceSecret}
import munit.FunSuite

/** `CommandSpec.sensitiveArgFields` / `sensitiveArgNames` — the compile-derived answer the runtime
  * redacts persisted command args with. `SensitiveCommandArgsSpec` proves the redaction end-to-end
  * through a live `Runtime`; this spec pins the two accessors themselves, including the
  * self-reference trap they exist to dodge (the canonical `case class FooCommand` +
  * `object FooCommand extends CommandSpec[..., FooCommand, ...]` shape, where a memoized `val`
  * would read back `null` during super-init and silently disable redaction).
  */
class SensitiveArgFieldsSpec extends FunSuite:

  /** An app-minted secret type: evidence is opt-in via a single `given`, exactly as an app would
    * declare it for its own credential-like value.
    */
  final case class ApiKey(value: String)

  object ApiKey:
    given SensitiveValue[ApiKey] with {}
    given Codec[ApiKey] =
      Codec.from(Decoder[String].map(ApiKey(_)), Encoder[String].contramap(_.value))

  final case class RotateArgs(
      accountId: String,
      apiKey: ApiKey,
      note: Option[String]
  ) derives MarcelCodec

  private object RotateSpec extends CommandSpec[Any, Unit, RotateArgs, Unit]:
    def access: AccessRule[Any, Unit, RotateArgs, Unit] = AccessRule.public[Any, RotateArgs]
    def validate(args: RotateArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: RotateArgs, db: TypedDb[Any]): List[EventDraft] = Nil

  final case class RenameArgs(accountId: String, name: String) derives MarcelCodec

  private object RenameSpec extends CommandSpec[Any, Unit, RenameArgs, Unit]:
    def access: AccessRule[Any, Unit, RenameArgs, Unit] = AccessRule.public[Any, RenameArgs]
    def validate(args: RenameArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: RenameArgs, db: TypedDb[Any]): List[EventDraft] = Nil

  final case class JoinArgs(
      room: String,
      apiKey: ApiKey,
      backupKey: Option[ApiKey],
      presence: PresenceSecret
  ) derives MarcelCodec

  private object JoinSpec extends CommandSpec[Any, Unit, JoinArgs, Unit]:
    def access: AccessRule[Any, Unit, JoinArgs, Unit] = AccessRule.public[Any, JoinArgs]
    def validate(args: JoinArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: JoinArgs, db: TypedDb[Any]): List[EventDraft] = Nil

  final case class RevokeKeyCommand(accountId: String, apiKey: ApiKey) derives MarcelCodec

  object RevokeKeyCommand extends CommandSpec[Any, Unit, RevokeKeyCommand, Unit]:
    def access: AccessRule[Any, Unit, RevokeKeyCommand, Unit] =
      AccessRule.public[Any, RevokeKeyCommand]
    def validate(args: RevokeKeyCommand, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: RevokeKeyCommand, db: TypedDb[Any]): List[EventDraft] = Nil

  // sensitiveArgNames

  test("sensitiveArgNames names the secret-typed field and nothing else"):
    assertEquals(RotateSpec.sensitiveArgNames, Set("apiKey"))

  test("sensitiveArgNames is empty when no arg field carries SensitiveValue evidence"):
    assertEquals(RenameSpec.sensitiveArgNames, Set.empty[String])

  test("sensitiveArgNames covers an Option-wrapped secret — an optional secret is still a secret"):
    assertEquals(JoinSpec.sensitiveArgNames, Set("apiKey", "backupKey", "presence"))

  test("sensitiveArgNames resolves on the canonical args-type-is-the-companion shape"):
    // The regression this guards: a memoized `val` trait param would be read back as `null` while
    // the companion is still initializing, silently persisting the secret in clear.
    assertEquals(RevokeKeyCommand.sensitiveArgNames, Set("apiKey"))

  // sensitiveArgFields (names + declared, the fail-closed key guard)

  test("sensitiveArgFields declares every arg field name, secret or not"):
    assertEquals(RotateSpec.sensitiveArgFields.declared, Set("accountId", "apiKey", "note"))

  test("sensitiveArgFields.declared is populated even when nothing is sensitive"):
    assertEquals(RenameSpec.sensitiveArgFields.declared, Set("accountId", "name"))
    assertEquals(RenameSpec.sensitiveArgFields.names, Set.empty[String])

  test("sensitiveArgFields.names is exactly what sensitiveArgNames exposes"):
    assertEquals(RotateSpec.sensitiveArgFields.names, RotateSpec.sensitiveArgNames)
    assertEquals(JoinSpec.sensitiveArgFields.names, JoinSpec.sensitiveArgNames)

  test("sensitiveArgFields.names is a subset of declared, so no guard can be defeated by a typo"):
    assert(
      clue(JoinSpec.sensitiveArgFields.names).subsetOf(clue(JoinSpec.sensitiveArgFields.declared))
    )

  test("sensitiveArgFields is non-null on the canonical args-type-is-the-companion shape"):
    assertEquals(
      RevokeKeyCommand.sensitiveArgFields.declared,
      Set("accountId", "apiKey")
    )

  // The derivation itself, independent of any spec

  test("the derived instance for a non-case-class type has no fields at all"):
    val forString = summon[SensitiveArgFields[String]]
    assertEquals(forString.names, Set.empty[String])
    assertEquals(forString.declared, Set.empty[String])
