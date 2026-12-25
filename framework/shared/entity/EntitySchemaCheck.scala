package marcel.entity

import marcel.core.*
import marcel.forms.*
import marcel.policy.{RecordKind, RecordReferenceMode}
import marcel.values.*

import io.circe.{Json, JsonObject}
import io.circe.syntax.*

import java.time.{Instant, LocalDate, LocalTime, YearMonth}

/** Boot-time check that each entity's circe `Codec` agrees with its declared `FieldDef` schema.
  *
  * The motivating bug: a Scala 3 enum field declared on an entity gets mapped (by the
  * `MarcelEntity` macro) to `FieldDef.Enum(values = <case names>)`, which expects a JSON string. If
  * the user wrote `derives Codec.AsObject` on the enum (the natural-looking choice), circe derives
  * a sum-type codec that emits tagged objects (`{"User": {}}`) instead of plain strings. Structural
  * validation rejects the entity at write time, with no compile-time signal — apps boot fine and
  * only break on the first command that touches the field.
  *
  * `EntitySchemaCheck.check` synthesizes a placeholder JSON value for each field (string → "",
  * number → 0, enum → first allowed case as a string, ref → "sample", etc.), then runs it through
  * the entity's decoder + encoder and verifies the re-encoded shape matches each `FieldDef`. Any
  * mismatch surfaces at boot with the entity name + field that's broken, rather than as a
  * mysterious 422 the first time a real command runs.
  *
  * Synthesis is constraint-aware: domain primitives (`Email`, `NonEmptyString`, `PositiveInt`, …)
  * carry validating decoders that reject placeholder zeros like `""` and `0`, so the sample for
  * each field is generated from the entity's `fieldConstraints` (e.g. `Email` →
  * "sample@example.com", `Positive` → 1, `MinLength(n)` → an n-char string). `FieldConstraint` is a
  * closed framework-owned enum mirroring exactly what each primitive's decoder validates, so a
  * satisfying sample always exists — a decoder rejection therefore always signals a real
  * Codec/FieldDef shape mismatch, never a domain-validation false positive.
  *
  * Two call sites: `Runtime.create` runs it at boot and crashes loudly on any error, and the
  * skeleton ships a `SchemaSelfCheckSpec` that runs it in every app's test suite so the agent's
  * compile+test loop catches the mismatch before the app even boots.
  */
object EntitySchemaCheck:

  /** Returns one error message per misconfigured entity, or `Nil` when everything aligns. At boot
    * `Runtime.create` logs the messages via `MarcelLog` and aborts — actionable for the app author.
    */
  def check(defs: List[EntityDef[?]]): List[String] =
    val byName = defs.map(value => value.name -> value).toMap
    defs.flatMap(value => checkRecordPolicy(value, byName) ++ checkOne(value).toList)

  private def checkRecordPolicy(
      ed: EntityDef[?],
      defs: Map[EntityName, EntityDef[?]]
  ): List[String] =
    val policy = ed.recordPolicy
    val lifecycleErrors = policy.kind match
      case RecordKind.LifecycleRecord =>
        val workflowErrors = ed.workflow match
          case None =>
            List(s"entity '${ed.name.value}': lifecycle-record needs a compiled workflow")
          case Some(workflow) if policy.lifecycleField.exists(_ != workflow.field) =>
            List(
              s"entity '${ed.name.value}': record policy lifecycle field does not match workflow field '${workflow.field}'"
            )
          case _ => Nil
        val fieldErrors = policy.lifecycleField.orElse(ed.workflow.map(_.field)) match
          case None => List(s"entity '${ed.name.value}': lifecycle-record needs a lifecycle field")
          case Some(field) if !ed.fields.contains(field) =>
            List(s"entity '${ed.name.value}': lifecycle field '$field' is not declared")
          case _ => Nil
        workflowErrors ++ fieldErrors
      case _ if policy.lifecycleField.nonEmpty =>
        List(s"entity '${ed.name.value}': only lifecycle-record may declare a lifecycle field")
      case _ => Nil
    val duplicateCaptureErrors = policy.references
      .flatMap(_.capturedFields.map(_.target))
      .groupBy(identity)
      .collect {
        case (target, values) if values.sizeIs > 1 =>
          s"entity '${ed.name.value}': capture target '$target' has more than one owner"
      }
      .toList
      .sorted
    val currentStateCaptureErrors =
      if policy.kind == RecordKind.CurrentState &&
        policy.references.exists(_.mode == RecordReferenceMode.Capture)
      then List(s"entity '${ed.name.value}': current-state references cannot capture fields")
      else Nil
    val captureErrors = policy.references.flatMap { reference =>
      val semanticErrors = reference.mode match
        case RecordReferenceMode.Identity if reference.capturedFields.nonEmpty =>
          List(
            s"entity '${ed.name.value}': identity reference '${reference.field}' cannot capture fields"
          )
        case RecordReferenceMode.Capture if reference.capturedFields.isEmpty =>
          List(
            s"entity '${ed.name.value}': capture reference '${reference.field}' needs captured fields"
          )
        case _ => Nil
      val deletionErrors =
        if policy.kind != RecordKind.CurrentState && reference.onDelete == OnDeleteRule.Nullify then
          List(s"entity '${ed.name.value}': record reference '${reference.field}' cannot nullify")
        else if policy.kind != RecordKind.CurrentState && policy.durable &&
          reference.onDelete == OnDeleteRule.Cascade
        then
          List(
            s"entity '${ed.name.value}': durable record reference '${reference.field}' cannot cascade"
          )
        else Nil
      ed.fields.get(reference.field) match
        case Some(FieldDef.Ref(_, target, _)) =>
          semanticErrors ++ deletionErrors ++ reference.capturedFields.flatMap { capture =>
            val source = defs.get(target).flatMap(_.fields.get(capture.source))
            val destination = ed.fields.get(capture.target)
            if source.isEmpty then
              List(
                s"entity '${ed.name.value}': capture source '${target.value}.${capture.source}' is not declared"
              )
            else if destination.isEmpty then
              List(
                s"entity '${ed.name.value}': capture target '${capture.target}' is not declared"
              )
            else if source != destination then
              List(
                s"entity '${ed.name.value}': capture '${capture.target}' must match '${target.value}.${capture.source}'"
              )
            else Nil
          }
        case _ =>
          semanticErrors ++ deletionErrors ++ List(
            s"entity '${ed.name.value}': record reference '${reference.field}' is not a ref field"
          )
    }
    val factErrors = policy.transitionFacts.flatMap { fact =>
      val target = defs.get(fact.entity)
      val targetKindErrors = target match
        case None =>
          List(s"entity '${ed.name.value}': transition fact '${fact.entity.value}' is not declared")
        case Some(value) if value.recordPolicy.kind != RecordKind.ImmutableRecord =>
          List(
            s"entity '${ed.name.value}': transition fact '${fact.entity.value}' is not immutable"
          )
        case _ => Nil
      val subjectErrors = target.flatMap(_.fields.get(fact.subjectField)) match
        case Some(FieldDef.Ref(_, subject, _)) if subject == ed.name => Nil
        case _ =>
          List(
            s"entity '${ed.name.value}': transition fact '${fact.entity.value}.${fact.subjectField}' " +
              s"must reference '${ed.name.value}'"
          )
      val edgePairErrors =
        if fact.fromField.isDefined == fact.toField.isDefined then Nil
        else
          List(
            s"entity '${ed.name.value}': transition fact '${fact.entity.value}' must declare " +
              "both fromField and toField, or neither"
          )
      val lifecycleShape =
        policy.lifecycleField.orElse(ed.workflow.map(_.field)).flatMap(ed.fields.get)
      val edgeShapeErrors = target.toList.flatMap { factDef =>
        List(fact.fromField, fact.toField).flatten.flatMap { field =>
          if lifecycleShape.nonEmpty && factDef.fields.get(field) == lifecycleShape then Nil
          else
            List(
              s"entity '${ed.name.value}': transition fact '${fact.entity.value}.$field' must " +
                "match the lifecycle field shape"
            )
        }
      }
      targetKindErrors ++ subjectErrors ++ edgePairErrors ++ edgeShapeErrors
    }
    lifecycleErrors ++ currentStateCaptureErrors ++ duplicateCaptureErrors ++ captureErrors ++ factErrors

  private def checkOne(ed: EntityDef[?]): Option[String] =
    // `FieldDef.Json` is the escape hatch — by definition the framework can't synthesize a sample
    // that's known to decode (the case class behind the field may demand any shape). Skipping the
    // whole entity's check when any field is Json is conservative: we lose enum/Instant signal
    // for sibling fields on the same entity, but the alternative (synthesizing per-shape Json
    // samples) needs more macro plumbing than is worth right now. Revisit when a real app hits
    // this and we want the granular check back.
    if ed.fields.exists((_, fd) => fd.isInstanceOf[FieldDef.Json]) then None
    else doCheckOne(ed)

  private def doCheckOne(ed: EntityDef[?]): Option[String] =
    val sampleObj: JsonObject = synthesizeSample(ed)
    val sampleJson: Json = Json.fromJsonObject(sampleObj)

    ed.decoder.decodeJson(sampleJson) match
      case Left(failure) =>
        val path = io.circe.CursorOp.opsToPath(failure.history)
        val hint = decoderFailureHint(ed, path)
        Some(
          s"entity '${ed.name.value}': decoder rejected synthesized sample — " +
            s"$hint DecodingFailure: ${failure.message} at $path"
        )

      case Right(value) =>
        // Cross-cast: we don't statically know the type, but `encoder` is `Encoder[A]` for the
        // same A the decoder just produced.
        val encoded: Json = ed.encoder.asInstanceOf[io.circe.Encoder[Any]](value)
        encoded.asObject match
          case None =>
            Some(
              s"entity '${ed.name.value}': encoder produced non-object JSON " +
                s"(expected a JSON object, got ${describeJson(encoded)})"
            )
          case Some(obj) => verifyShape(ed, obj)

  /** Look up the failing field in `ed.fields` to give a fix-pointer specific to its FieldDef.
    *
    *   - `DateTime` (i.e. `Instant`) decoded as something non-number: nearly always means the
    *     entity derives `Codec.AsObject` directly, picking up circe's ISO-8601 string codec.
    *     `MarcelCodec` injects the epoch-millis codec.
    *   - `Enum` decoded as something non-string: the chat-frances7 bug — derive `EnumCodec` on the
    *     enum, not `Codec.AsObject`.
    *   - other / unknown path: generic hint.
    */
  private def decoderFailureHint(ed: EntityDef[?], path: String): String =
    // The path looks like ".scheduledAt" or ".items[0].name" — pick the leading field name.
    val leadField = path.stripPrefix(".").takeWhile(c => c != '.' && c != '[')
    ed.fields.get(leadField) match
      case Some(FieldDef.DateTime(_, _)) =>
        s"field '$leadField' is `Instant` (FieldDef.DateTime, JSON number) but the decoder " +
          "rejected a number — the entity is almost certainly using `derives Codec.AsObject` " +
          "directly (circe's default `Decoder[Instant]` expects ISO-8601 strings). Replace " +
          s"with `derives MarcelCodec, MarcelEntity` on ${ed.name.value}."
      case Some(FieldDef.Enum(_, _, _, _)) =>
        s"field '$leadField' is an enum (FieldDef.Enum, plain JSON string). The enum probably " +
          "derives `Codec.AsObject` instead of `EnumCodec`, so its codec emits a tagged object " +
          "(`{\"User\": {}}`). Replace `derives Codec.AsObject` on the enum with `derives " +
          "EnumCodec`."
      case _ =>
        "likely a Codec/FieldDef mismatch."

  private def verifyShape(ed: EntityDef[?], encoded: JsonObject): Option[String] =
    // Per-field shape check: for every declared field, the encoded JSON value must satisfy the
    // FieldDef's type contract (string for Str/DateOnly/Enum/Ref, number for Num/DateTime/Money,
    // boolean for Bool). Framework fields can be absent. Unknown extra fields are tolerated here
    // — `Writer.validateAllFields` catches those at write time and the right message comes from
    // there.
    ed.fields.iterator
      .flatMap { (name, fd) =>
        encoded(name) match
          case None =>
            // Required fields with no default would fail the writer too — but to keep the
            // self-check focused on Codec/FieldDef agreement we don't re-check requiredness here.
            None
          case Some(v) =>
            fieldShapeError(ed, name, fd, v)
      }
      .nextOption()

  private def fieldShapeError(
      ed: EntityDef[?],
      name: String,
      fd: FieldDef,
      v: Json
  ): Option[String] =
    Option
      .unless(v.isNull)(shapeMismatch(name, fd, v))
      .flatten
      .map(mismatch => s"entity '${ed.name.value}', field '$name': encoder produced $mismatch")

  private def shapeMismatch(name: String, fd: FieldDef, v: Json): Option[String] = fd match
    case FieldDef.Str(_, _) => expect(v.isString, v, "FieldDef.Str expects a JSON string")
    case FieldDef.Num(_, _, _) | FieldDef.DateTime(_, _) | FieldDef.Money(_, _, _) |
        FieldDef.Duration(_, _) =>
      expect(v.isNumber, v, "FieldDef expects a JSON number")
    case FieldDef.Bool(_, _) => expect(v.isBoolean, v, "FieldDef.Bool expects a JSON boolean")
    case FieldDef.DateOnly(_, _) => expect(v.isString, v, "FieldDef.DateOnly expects a JSON string")
    case FieldDef.DateTimeInterval(_, _) | FieldDef.DateInterval(_, _, _) |
        FieldDef.MonthInterval(_, _, _) | FieldDef.TimeOfDayInterval(_, _) =>
      IntervalField
        .error(name, fd, v)
        .map(_ =>
          s"${v.noSpaces}, which the interval's decoder rejects; " +
            "declare the field with the framework interval type and its own codec"
        )
    // A string outside `allowed` is the writer's to reject, not a codec bug.
    case FieldDef.Enum(_, _, allowed, _) =>
      expect(
        v.isString,
        v,
        s"FieldDef.Enum expects a plain JSON string matching one of ${allowed.mkString(",")}. " +
          "If this is a Scala 3 enum, replace `derives Codec.AsObject` with `derives EnumCodec`."
      )
    case FieldDef.Ref(_, _, _) => expect(v.isString, v, "FieldDef.Ref expects a JSON string")
    case FieldDef.File(_) => expect(v.isString, v, "FieldDef.File expects a JSON string")
    case FieldDef.Json(_) => None

  private def expect(isExpected: Boolean, v: Json, expectation: String): Option[String] =
    Option.unless(isExpected)(s"${describeJson(v)}, $expectation")

  private def synthesizeSample(ed: EntityDef[?]): JsonObject =
    val frameworkKeys: Set[String] = ed.frameworkFields match
      case Some(ff) => Set(ff.id, ff.createdAt, ff.updatedAt)
      case None => Set.empty

    val declared: List[(String, Json)] = ed.fields.iterator.map { (name, fd) =>
      name -> sampleFor(fd, ed.fieldConstraints.getOrElse(name, Nil))
    }.toList

    // Framework fields are required by the case class but absent from `ed.fields`. Provide
    // placeholders so the case class's decoder sees a well-formed object.
    val frameworkPairs: List[(String, Json)] = ed.frameworkFields match
      case Some(ff) =>
        List(
          ff.id -> Json.fromString("sample"),
          ff.createdAt -> Json.fromLong(0L),
          ff.updatedAt -> Json.fromLong(0L)
        )
      case None => Nil

    JsonObject.fromIterable(frameworkPairs ++ declared.filterNot(p => frameworkKeys.contains(p._1)))

  private def describeJson(j: Json): String = j.fold(
    jsonNull = "null",
    jsonBoolean = _ => "boolean",
    jsonNumber = _ => "number",
    jsonString = _ => "string",
    jsonArray = _ => "array",
    jsonObject = _ => "object"
  )

  /** Synthesize a JSON value of the FieldDef's shape that also satisfies the field's declared
    * `FieldConstraint`s, so validating decoders of constrained domain primitives (Email,
    * PositiveInt, …) accept it. A declared schema default wins when present — if the default itself
    * violates the primitive's decoder, that IS a real misconfiguration worth flagging.
    */
  // complexity-allow: keep one case per FieldDef variant.
  private def sampleFor(fd: FieldDef, constraints: List[FieldConstraint]): Json = fd match
    case FieldDef.Str(_, d) => Json.fromString(d.getOrElse(stringSample(constraints)))
    case FieldDef.Num(_, _, d) => Json.fromDoubleOrNull(d.getOrElse(numberSample(constraints)))
    case FieldDef.Bool(_, d) => Json.fromBoolean(d.getOrElse(false))
    case FieldDef.DateOnly(_, d) => Json.fromString(d.getOrElse("1970-01-01"))
    case FieldDef.DateTime(_, d) => Json.fromLong(d.getOrElse(0L))
    case FieldDef.Money(_, _, d) => Json.fromLong(d.getOrElse(numberSample(constraints).toLong))
    case FieldDef.Duration(_, d) => Json.fromLong(d.getOrElse(numberSample(constraints).toLong))
    case FieldDef.DateTimeInterval(_, d) => d.getOrElse(dateTimeIntervalSample).asJson
    case FieldDef.DateInterval(_, _, d) => d.getOrElse(dateIntervalSample).asJson
    case FieldDef.MonthInterval(_, _, d) => d.getOrElse(monthIntervalSample).asJson
    case FieldDef.TimeOfDayInterval(_, d) => d.getOrElse(timeOfDayIntervalSample).asJson
    case FieldDef.Enum(_, _, values, d) =>
      Json.fromString(d.orElse(values.headOption).getOrElse(""))
    case FieldDef.Ref(_, _, _) => Json.fromString("sample")
    case FieldDef.File(_) => Json.fromString("sample")
    // No structural sample possible (any JSON works). Empty object is harmless for the codec
    // shape check — the entity's decoder gets to decide if it can read an empty object back.
    case FieldDef.Json(_) => Json.obj()

  private val dateTimeIntervalSample = DateTimeInterval(
    Instant.parse("2026-05-04T12:00:00Z"),
    Instant.parse("2026-05-04T13:00:00Z")
  )()
  private val dateIntervalSample: DateInterval =
    DateInterval.Exclusive(LocalDate.of(2026, 5, 4), LocalDate.of(2026, 5, 5))()
  private val monthIntervalSample: MonthInterval =
    MonthInterval.Exclusive(YearMonth.of(2026, 5), YearMonth.of(2026, 6))()
  private val timeOfDayIntervalSample =
    TimeOfDayInterval(LocalTime.of(9, 0), LocalTime.of(18, 0))()

  // Every string shape constraint needs a sample or app boot can fail.
  private def stringSample(constraints: List[FieldConstraint]): String =
    if constraints.contains(FieldConstraint.Email) then "sample@example.com"
    else if constraints.contains(FieldConstraint.Url) then "https://example.com"
    else if constraints.contains(FieldConstraint.Slug) then "sample"
    else if constraints.contains(FieldConstraint.Phone) then "+5511999999999"
    else if constraints.contains(FieldConstraint.HexColor) then "#2563eb"
    else if constraints.contains(FieldConstraint.LocalTime) then "09:30"
    else if constraints.contains(FieldConstraint.YearMonth) then "2026-05"
    else if constraints.contains(FieldConstraint.YearWeek) then "2026-W01"
    else
      val minLength = constraints
        .collect { case FieldConstraint.MinLength(n) => n }
        .maxOption
        .getOrElse(0)
      val nonBlankFloor = if constraints.contains(FieldConstraint.NonBlank) then 1 else 0
      "x" * math.max(minLength, nonBlankFloor)

  /** A number satisfying every constraint in the list: the largest lower bound across
    * Positive/NonNegative/Between. Upper bounds only come from Between, whose own min is already
    * one of the lower bounds — so the result stays in range whenever the constraints are jointly
    * satisfiable (always true for constraints emitted by a single MarcelPrimitive).
    */
  private def numberSample(constraints: List[FieldConstraint]): Double =
    constraints
      .collect {
        case FieldConstraint.Positive => 1.0
        case FieldConstraint.NonNegative => 0.0
        case FieldConstraint.Between(min, _) => min.toDouble
      }
      .maxOption
      .getOrElse(0.0)
