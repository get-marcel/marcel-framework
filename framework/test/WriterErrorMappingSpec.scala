package marcel.test

import io.circe.DecodingFailure
import marcel.core.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.i18n.{FrameworkCopy, Message, Messages}
import munit.FunSuite

/** Covers the `WriterError.toOperationError` projection used by the runtime to convert structural
  * validation failures into `OperationError` values that fit the standard rejection path (logged,
  * persisted as `CommandRejected`, emitted on the wire as `errors[].code`). Each subtype maps to a
  * specific `OperationError` constructor so the field/ref context survives.
  *
  * The table at the bottom covers every member at once: the sentence a person reads, in both
  * languages the framework ships, and the shape the rejection lands on.
  */
class WriterErrorMappingSpec extends FunSuite:

  test("InvalidEnumValue -> Field carrying the offending field name") {
    val err = WriterError.InvalidEnumValue("role", List("User", "Assistant"))
    err.toOperationError match
      case OperationError.Field(field, code, message, _) =>
        assertEquals(field, "role")
        assertEquals(code, "INVALID_ENUM_VALUE")
        assertEquals(Messages.source(message), "role must be one of User, Assistant")
      case other => fail(s"expected Field, got $other")
  }

  test("TypeMismatch -> Field with the field name") {
    val err = WriterError.TypeMismatch("age", WriterError.TypeMismatchReason.Number)
    err.toOperationError match
      case OperationError.Field(field, code, _, _) =>
        assertEquals(field, "age")
        assertEquals(code, "TYPE_MISMATCH")
      case other => fail(s"expected Field, got $other")
  }

  test("RequiredFieldMissing -> Field with the missing field name") {
    val err = WriterError.RequiredFieldMissing(EntityName("user"), "email")
    err.toOperationError match
      case OperationError.Field(field, code, _, _) =>
        assertEquals(field, "email")
        assertEquals(code, "REQUIRED_FIELD_MISSING")
      case other => fail(s"expected Field, got $other")
  }

  test("UnknownField -> Field with the unknown field name") {
    val err = WriterError.UnknownField(EntityName("user"), "bogus")
    err.toOperationError match
      case OperationError.Field(field, code, _, _) =>
        assertEquals(field, "bogus")
        assertEquals(code, "UNKNOWN_FIELD")
      case other => fail(s"expected Field, got $other")
  }

  test("RefNotFound -> Field with the ref-bearing field name") {
    val err = WriterError.RefNotFound("author", "u1", EntityName("user"))
    err.toOperationError match
      case OperationError.Field(field, code, _, _) =>
        assertEquals(field, "author")
        assertEquals(code, "REF_NOT_FOUND")
      case other => fail(s"expected Field, got $other")
  }

  test("MissingRef -> Reference carrying entity + ref") {
    val err = WriterError.MissingRef(EntityName("user"), Ref("abc"))
    err.toOperationError match
      case OperationError.Reference(entity, ref, code, _, _) =>
        assertEquals(entity, EntityName("user"))
        assertEquals(ref, Ref("abc"))
        assertEquals(code, "MISSING_REF")
      case other => fail(s"expected Reference, got $other")
  }

  test("UnknownEntity -> Form (no field/ref to attach)") {
    val err = WriterError.UnknownEntity(EntityName("ghost"))
    err.toOperationError match
      case OperationError.Form(code, message, _) =>
        assertEquals(code, "UNKNOWN_ENTITY")
        assert(Messages.source(message).contains("ghost"))
      case other => fail(s"expected Form, got $other")
  }

  test("SystemEntityNotWritable -> Form (no field/ref to attach)") {
    val err = WriterError.SystemEntityNotWritable(EntityName("migrationRecord"))
    err.toOperationError match
      case OperationError.Form(code, message, _) =>
        assertEquals(code, "SYSTEM_ENTITY_NOT_WRITABLE")
        assert(Messages.source(message).contains("migrationRecord"))
      case other => fail(s"expected Form, got $other")
  }

  test("InvalidEffectReconciliationState -> Conflict for stale reconciliation") {
    val err = WriterError.InvalidEffectReconciliationState(Ref("effect-1"), "Sent(1000)")
    err.toOperationError match
      case OperationError.Conflict(currentVersion, code, message, _) =>
        assertEquals(currentVersion, None)
        assertEquals(code, "EFFECT_NOT_NEEDS_MANUAL_RECONCILIATION")
        assert(Messages.source(message).contains("effect-1"), message)
      case other => fail(s"expected Conflict, got $other")
  }

  test("FrameworkIdMismatch -> Field carrying the framework id field name") {
    val err = WriterError.FrameworkIdMismatch(EntityName("task"), "id", Ref("r1"), "\"OTHER\"")
    err.toOperationError match
      case OperationError.Field(field, code, message, _) =>
        assertEquals(field, "id")
        assertEquals(code, "FRAMEWORK_ID_MISMATCH")
        assert(Messages.source(message).contains("task r1"), message)
      case other => fail(s"expected Field, got $other")
  }

  test("InvalidJobAttempt -> Form carrying the lifecycle reason") {
    val err = WriterError.InvalidJobAttempt(Ref("job-1"), "workerId must be concrete")
    err.toOperationError match
      case OperationError.Form(code, message, _) =>
        assertEquals(code, "INVALID_JOB_ATTEMPT")
        assert(Messages.source(message).contains("job-1"), message)
        assert(Messages.source(message).contains("workerId must be concrete"), message)
      case other => fail(s"expected Form, got $other")
  }

  test("InvalidJobLeaseRenewal -> Form carrying the fence reason") {
    val err = WriterError.InvalidJobLeaseRenewal(Ref("job-1"), "owner does not match")
    err.toOperationError match
      case OperationError.Form(code, message, _) =>
        assertEquals(code, "INVALID_JOB_LEASE_RENEWAL")
        assert(Messages.source(message).contains("job-1"), message)
        assert(Messages.source(message).contains("owner does not match"), message)
      case other => fail(s"expected Form, got $other")
  }

  // Every member, once: the sentence it shows a person and the shape it projects
  // onto. `memberName` matches exhaustively, so a new WriterError member cannot
  // be added without landing in this table — the compiler refuses the match, and
  // the sample-count assertion refuses a member with no sample.

  private val userEntity = EntityName("user")
  private val bookingEntity = EntityName("booking")

  /** Where a rejection lands on a form: the variant, plus the field it attaches to. */
  private enum Shape:
    case Field(name: String)
    case Form
    case Reference(entity: EntityName, ref: Ref)
    case Permission
    case Conflict(field: Option[String])
    case Defect

  private def shapeOf(error: OperationError): Shape = error match
    case OperationError.Field(field, _, _, _) => Shape.Field(field)
    case OperationError.Form(_, _, _) => Shape.Form
    case OperationError.Reference(entity, ref, _, _, _) => Shape.Reference(entity, ref)
    case OperationError.Permission(_, _, _) => Shape.Permission
    case OperationError.Conflict(field, _, _, _) => Shape.Conflict(field)
    case _: OperationError.Defect => Shape.Defect

  private def memberName(error: WriterError): String = error match
    case _: WriterError.InvalidEffectLifecycle => "InvalidEffectLifecycle"
    case _: WriterError.InvalidJobLifecycle => "InvalidJobLifecycle"
    case WriterError.EmptyEffectReconciliationExplanation =>
      "EmptyEffectReconciliationExplanation"
    case _: WriterError.InvalidEffectReconciliationState => "InvalidEffectReconciliationState"
    case _: WriterError.UnknownEntity => "UnknownEntity"
    case _: WriterError.MissingRef => "MissingRef"
    case _: WriterError.RefAlreadyExists => "RefAlreadyExists"
    case _: WriterError.UnknownField => "UnknownField"
    case _: WriterError.RequiredFieldMissing => "RequiredFieldMissing"
    case _: WriterError.TypeMismatch => "TypeMismatch"
    case _: WriterError.InvalidEnumValue => "InvalidEnumValue"
    case _: WriterError.RefNotFound => "RefNotFound"
    case _: WriterError.EmptyScopeMutation => "EmptyScopeMutation"
    case _: WriterError.UnknownScope => "UnknownScope"
    case _: WriterError.SystemEntityNotWritable => "SystemEntityNotWritable"
    case _: WriterError.FrameworkIdMismatch => "FrameworkIdMismatch"
    case _: WriterError.ValidationFailed => "ValidationFailed"
    case _: WriterError.UndecodableCandidate => "UndecodableCandidate"
    case _: WriterError.IllegalTransition => "IllegalTransition"
    case _: WriterError.TerminalStateFrozen => "TerminalStateFrozen"
    case _: WriterError.InvalidInitialState => "InvalidInitialState"
    case _: WriterError.DeleteForbiddenInState => "DeleteForbiddenInState"
    case _: WriterError.InvalidTransitionLabel => "InvalidTransitionLabel"
    case _: WriterError.MissingWorkflowState => "MissingWorkflowState"
    case _: WriterError.ImmutableRecordUpdated => "ImmutableRecordUpdated"
    case _: WriterError.LifecycleTermsUpdated => "LifecycleTermsUpdated"
    case _: WriterError.LifecycleRecordMissingWorkflow => "LifecycleRecordMissingWorkflow"
    case _: WriterError.DurableRecordDeleted => "DurableRecordDeleted"
    case _: WriterError.CapturedFieldMismatch => "CapturedFieldMismatch"
    case _: WriterError.TransitionFactCardinality => "TransitionFactCardinality"
    case _: WriterError.TransitionFactNotImmutable => "TransitionFactNotImmutable"
    case _: WriterError.TransitionFactEdgeMismatch => "TransitionFactEdgeMismatch"
    case _: WriterError.PermissionDenied => "PermissionDenied"
    case _: WriterError.OwnerFieldImmutable => "OwnerFieldImmutable"
    case _: WriterError.InvalidJobAttempt => "InvalidJobAttempt"
    case _: WriterError.InvalidJobLeaseRenewal => "InvalidJobLeaseRenewal"
    case _: WriterError.InvalidJobOutcome => "InvalidJobOutcome"

  /** One sample per member: the error, its English sentence, its pt-BR sentence, and the shape
    * `toOperationError` projects it onto.
    */
  private val members: List[(WriterError, String, String, Shape)] = List(
    (
      WriterError.InvalidEffectLifecycle(Ref("te-1"), "already settled"),
      "Effect te-1 cannot change state: already settled",
      "O efeito te-1 não pode mudar de estado: already settled",
      Shape.Form
    ),
    (
      WriterError.InvalidJobLifecycle(Ref("job-1"), "already settled"),
      "Job job-1 cannot change state: already settled",
      "O job job-1 não pode mudar de estado: already settled",
      Shape.Form
    ),
    (
      WriterError.EmptyEffectReconciliationExplanation,
      "Reconciling an effect requires an explanation from the operator",
      "Reconciliar um efeito exige uma explicação do operador",
      Shape.Form
    ),
    (
      WriterError.InvalidEffectReconciliationState(Ref("te-1"), "Sent"),
      "Effect te-1 is Sent; it can only be reconciled from NeedsManualReconciliation",
      "O efeito te-1 está Sent; só é possível reconciliar a partir de NeedsManualReconciliation",
      Shape.Conflict(None)
    ),
    (
      WriterError.UnknownEntity(EntityName("ghost")),
      "Unknown entity ghost",
      "Entidade desconhecida: ghost",
      Shape.Form
    ),
    (
      WriterError.MissingRef(userEntity, Ref("u1")),
      "user u1 does not exist",
      "user u1 não existe",
      Shape.Reference(userEntity, Ref("u1"))
    ),
    (
      WriterError.RefAlreadyExists(userEntity, Ref("u1")),
      "user u1 already exists",
      "user u1 já existe",
      Shape.Reference(userEntity, Ref("u1"))
    ),
    (
      WriterError.UnknownField(userEntity, "nickname"),
      "Unknown field nickname in user",
      "Campo desconhecido nickname em user",
      Shape.Field("nickname")
    ),
    (
      WriterError.RequiredFieldMissing(userEntity, "email"),
      "Required field email is missing in user",
      "O campo obrigatório email está faltando em user",
      Shape.Field("email")
    ),
    (
      WriterError.TypeMismatch("age", WriterError.TypeMismatchReason.Number),
      "age must be a number",
      "age precisa ser um número",
      Shape.Field("age")
    ),
    (
      WriterError.InvalidEnumValue("role", List("User", "Assistant")),
      "role must be one of User, Assistant",
      "role precisa ser um destes: User, Assistant",
      Shape.Field("role")
    ),
    (
      WriterError.RefNotFound("author", "u1", userEntity),
      "author points at a user that does not exist",
      "author aponta para um(a) user que não existe",
      Shape.Field("author")
    ),
    (
      WriterError.EmptyScopeMutation(Ref("u1")),
      "The scope grant or revoke for u1 carries no scopes",
      "A concessão ou revogação de escopos para u1 não traz nenhum escopo",
      Shape.Form
    ),
    (
      WriterError.UnknownScope(PermissionScope("things:manage")),
      "Scope things:manage is not declared in the app's scope registry",
      "O escopo things:manage não está declarado no registro de escopos do app",
      Shape.Form
    ),
    (
      WriterError.SystemEntityNotWritable(EntityName("migrationRecord")),
      "migrationRecord is a system entity and cannot be written from a command handler",
      "migrationRecord é uma entidade do sistema e não pode ser escrita por um handler de comando",
      Shape.Form
    ),
    (
      WriterError.FrameworkIdMismatch(EntityName("task"), "id", Ref("r1"), "other"),
      "Field id carries id other but the event targets task r1",
      "O campo id traz o id other, mas o evento aponta para task r1",
      Shape.Field("id")
    ),
    (
      WriterError.ValidationFailed(ValidationError.Field("email", ValidationCode.InvalidEmail)),
      "Enter a valid email address",
      "Informe um e-mail válido",
      Shape.Field("email")
    ),
    (
      WriterError.UndecodableCandidate(
        EntityName("task"),
        UnstorableRecord.Undecodable(
          QueryDecodeFailure(DecodingFailure("Missing required field", Nil))
        )
      ),
      "The form has errors",
      "O formulário tem erros",
      Shape.Form
    ),
    (
      WriterError.IllegalTransition(bookingEntity, "status", "Pending", "Done"),
      "booking.status: 'Pending' to 'Done' is not a declared transition",
      "booking.status: 'Pending' para 'Done' não é uma transição declarada",
      Shape.Conflict(Some("status"))
    ),
    (
      WriterError.TerminalStateFrozen(bookingEntity, "status", "Cancelled"),
      "This booking is in the final state 'Cancelled' and cannot be changed",
      "Este(a) booking está no estado final 'Cancelled' e não pode ser alterado(a)",
      Shape.Conflict(Some("status"))
    ),
    (
      WriterError.InvalidInitialState(bookingEntity, "status", "Pending", "Done"),
      "booking.status must start at 'Pending', but is 'Done'",
      "booking.status precisa começar em 'Pending', mas está 'Done'",
      Shape.Field("status")
    ),
    (
      WriterError.DeleteForbiddenInState(bookingEntity, "status", "Confirmed"),
      "A booking in state 'Confirmed' cannot be deleted",
      "Um(a) booking no estado 'Confirmed' não pode ser excluído(a)",
      Shape.Conflict(Some("status"))
    ),
    (
      WriterError.InvalidTransitionLabel(bookingEntity, "Confirm!", "not a slug"),
      "booking: the transition label 'Confirm!' was rejected — not a slug",
      "booking: o rótulo de transição 'Confirm!' foi recusado — not a slug",
      Shape.Form
    ),
    (
      WriterError.MissingWorkflowState(bookingEntity, "status"),
      "booking.status has no current value",
      "booking.status não tem valor atual",
      Shape.Conflict(Some("status"))
    ),
    (
      WriterError.ImmutableRecordUpdated(EntityName("invoice")),
      "invoice is an immutable record; create a correction, a reversal, or a superseding record",
      "invoice é um registro imutável; crie uma correção, um estorno ou um registro que o substitua",
      Shape.Conflict(None)
    ),
    (
      WriterError.LifecycleTermsUpdated(EntityName("subscription"), List("plan", "priceCents")),
      "subscription is a lifecycle record; only its lifecycle field may change " +
        "(attempted: plan, priceCents)",
      "subscription é um registro de ciclo de vida; só o campo de ciclo de vida pode mudar " +
        "(tentou: plan, priceCents)",
      Shape.Conflict(None)
    ),
    (
      WriterError.LifecycleRecordMissingWorkflow(EntityName("subscription")),
      "subscription is a lifecycle record but has no compiled workflow",
      "subscription é um registro de ciclo de vida, mas não tem workflow compilado",
      Shape.Form
    ),
    (
      WriterError.DurableRecordDeleted(EntityName("invoice")),
      "invoice is a durable record; cancel, void, reverse, or supersede it instead",
      "invoice é um registro durável; cancele, anule, estorne ou substitua em vez de excluir",
      Shape.Conflict(None)
    ),
    (
      WriterError.CapturedFieldMismatch(
        bookingEntity,
        "priceCents",
        EntityName("service"),
        "priceCents"
      ),
      "booking.priceCents must equal the captured service.priceCents",
      "booking.priceCents precisa ser igual ao service.priceCents capturado",
      Shape.Field("priceCents")
    ),
    (
      WriterError.TransitionFactCardinality(bookingEntity, "confirm", EntityName("payment"), 2),
      "The 'confirm' transition of booking requires exactly one payment; found 2",
      "A transição 'confirm' de booking exige exatamente um(a) payment; encontrou 2",
      Shape.Form
    ),
    (
      WriterError.TransitionFactNotImmutable(EntityName("payment")),
      "payment is used as a transition fact and must be an immutable record",
      "payment é usado(a) como fato de transição e precisa ser um registro imutável",
      Shape.Form
    ),
    (
      WriterError.TransitionFactEdgeMismatch(bookingEntity, "status", "from"),
      "booking.status does not match the transition's from state",
      "booking.status não corresponde ao estado from da transição",
      Shape.Field("status")
    ),
    (
      WriterError.PermissionDenied(
        OperationError.Permission("FORBIDDEN", Message(FrameworkCopy.forbidden))
      ),
      "You do not have permission to do this.",
      "Você não tem permissão para fazer isso.",
      Shape.Permission
    ),
    (
      WriterError.OwnerFieldImmutable(EntityName("note"), "author"),
      "note.author is the owner field and cannot be rewritten",
      "note.author é o campo de dono e não pode ser reescrito",
      Shape.Field("author")
    ),
    (
      WriterError.InvalidJobAttempt(Ref("job-1"), "workerId must be concrete"),
      "Job job-1 cannot start a new attempt: workerId must be concrete",
      "O job job-1 não pode iniciar uma nova tentativa: workerId must be concrete",
      Shape.Form
    ),
    (
      WriterError.InvalidJobLeaseRenewal(Ref("job-1"), "owner does not match"),
      "Job job-1 cannot renew its attempt lease: owner does not match",
      "O job job-1 não pode renovar o lease da tentativa atual: owner does not match",
      Shape.Form
    ),
    (
      WriterError.InvalidJobOutcome(Ref("job-1"), "not running"),
      "Job job-1 cannot accept this outcome: not running",
      "O job job-1 não pode aceitar este desfecho: not running",
      Shape.Form
    )
  )

  test("the table carries exactly one sample per WriterError member") {
    val names = members.map((error, _, _, _) => memberName(error))
    assertEquals(names.distinct.size, names.size, s"duplicated samples: $names")
    // Bump alongside `memberName` when a member is added: the compiler already refuses the
    // non-exhaustive match, this refuses a member nobody wrote a sample for.
    assertEquals(names.size, 37)
  }

  test("every WriterError renders its message in English and in pt-BR") {
    members.foreach { (error, english, portuguese, _) =>
      FrameworkCatalog.assertRenders(error.userMessage, english, portuguese)
    }
  }

  test("each expected value is its own sentence in English and in pt-BR") {
    val samples: List[(WriterError, String, String)] = List(
      (
        WriterError.TypeMismatch("name", WriterError.TypeMismatchReason.Text),
        "name must be a string",
        "name precisa ser um texto"
      ),
      (
        WriterError.TypeMismatch("active", WriterError.TypeMismatchReason.TrueOrFalse),
        "active must be true or false",
        "active precisa ser verdadeiro ou falso"
      ),
      (
        WriterError.TypeMismatch("day", WriterError.TypeMismatchReason.CalendarDate),
        "day must be a calendar-valid YYYY-MM-DD date",
        "day precisa ser uma data válida no formato AAAA-MM-DD"
      ),
      (
        WriterError.TypeMismatch("startAt", WriterError.TypeMismatchReason.EpochMillis),
        "startAt must be an instant in epoch milliseconds",
        "startAt precisa ser um instante em milissegundos desde a época Unix"
      ),
      (
        WriterError.TypeMismatch(
          "startAt",
          WriterError.TypeMismatchReason.EpochMillisLooksLikeSeconds(1700000000)
        ),
        "startAt must be in epoch milliseconds, but 1,700,000,000 decodes to the early 1970s — " +
          "it looks like epoch seconds (multiply by 1000?)",
        "startAt precisa estar em milissegundos desde a época Unix, mas 1.700.000.000 cai no " +
          "início dos anos 1970 — parece estar em segundos (multiplicar por 1000?)"
      ),
      (
        WriterError
          .TypeMismatch(
            "startAt",
            WriterError.TypeMismatchReason.EpochMillisOutOfRange(8000000000000L)
          ),
        "startAt must be in epoch milliseconds between 1900-01-01 and 2200-01-01, " +
          "got 8,000,000,000,000",
        "startAt precisa estar em milissegundos desde a época Unix, entre 1900-01-01 e " +
          "2200-01-01; recebeu 8.000.000.000.000"
      ),
      (
        WriterError.TypeMismatch("price", WriterError.TypeMismatchReason.Cents),
        "price must be a whole number of cents",
        "price precisa ser um número inteiro de centavos"
      ),
      (
        WriterError.TypeMismatch("length", WriterError.TypeMismatchReason.Milliseconds),
        "length must be a whole number of milliseconds",
        "length precisa ser um número inteiro de milissegundos"
      ),
      (
        WriterError.TypeMismatch("photo", WriterError.TypeMismatchReason.StoredFileKey),
        "photo must be the key of a stored file",
        "photo precisa ser a chave de um arquivo armazenado"
      ),
      (
        WriterError
          .TypeMismatch("price", WriterError.TypeMismatchReason.CentsOutOfRange(2000000000000000L)),
        "price must be in cents between -1e15 and 1e15, got 2,000,000,000,000,000 — " +
          "unit corruption?",
        "price precisa estar em centavos, entre -1e15 e 1e15; recebeu 2.000.000.000.000.000 — " +
          "unidade corrompida?"
      )
    )
    samples.foreach { (error, english, portuguese) =>
      FrameworkCatalog.assertRenders(error.userMessage, english, portuguese)
    }
  }

  test("a type mismatch persisted with an expected-type argument still renders") {
    val persisted =
      """{"kind":"text","source":"{field} must be {expected}",
        |"args":{"field":{"kind":"text","value":"age"},
        |"expected":{"kind":"text","value":"a number"}}}""".stripMargin
    io.circe.parser.decode[Message](persisted) match
      case Right(message) =>
        FrameworkCatalog.assertRenders(message, "age must be a number", "age precisa ser a number")
      case Left(error) => fail(s"persisted type mismatch does not decode: $error")
  }

  test("the English rendering is what getMessage and the log line carry") {
    members.foreach { (error, english, _, _) =>
      assertEquals(error.message, english)
      assertEquals(error.getMessage, english)
    }
  }

  test("toOperationError projects every member onto its declared shape") {
    members.foreach { (error, _, _, shape) =>
      assertEquals(shapeOf(error.toOperationError), shape, s"${memberName(error)} landed wrong")
    }
  }

  test("code + message survive the projection unchanged") {
    members.foreach { (error, _, _, _) =>
      val projected = error.toOperationError
      assertEquals(OperationError.code(projected), error.code)
      assertEquals(OperationError.message(projected), error.userMessage)
    }
  }
