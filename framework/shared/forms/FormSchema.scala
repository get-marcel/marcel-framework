package marcel.forms

import marcel.core.{EntityDef, EntityName, Version}
import marcel.entity.{Patch, PatchSchema}
import marcel.i18n.Locale
import marcel.schema.{FormField, SchemaEntityDoc, SchemaForm}

import io.circe.{Decoder, Json}
import scala.annotation.{publicInBinary, unused}
import scala.compiletime.{constValue, erasedValue, summonFrom, summonInline}
import scala.deriving.Mirror

/** A `Patch[S]` argument appears in `form` as the fields of `S`, named as `FormPath.within` names
  * them.
  */
trait FormSchema[A]:
  def form: SchemaForm

  /** Throws `IllegalStateException` for a type with a `Patch` argument: its form parses through a
    * `CommandFormHandle` given a row with `editing`.
    */
  def parse(values: Map[String, String], locale: Locale): Either[List[ValidationError], A]

  private[marcel] def patchArgs: List[PatchArg] = Nil

  private[marcel] lazy val patchFields: Map[String, PatchArg.Field[?]] =
    patchArgs.flatMap(_.fields).map(field => field.path -> field).toMap

  private[marcel] def parseBound(
      drafts: Map[String, String],
      @unused edited: Set[String],
      @unused rows: Map[String, EditedRow],
      locale: Locale
  ): Either[List[ValidationError], A] =
    parse(drafts, locale)

object FormSchema extends LowPriorityFormSchema:
  final class Impl[A] @publicInBinary private[marcel] (
      val form: SchemaForm,
      decoder: Decoder[A],
      validator: MarcelValidator[A],
      override private[marcel] val patchArgs: List[PatchArg]
  ) extends FormSchema[A]:
    def this(form: SchemaForm, decoder: Decoder[A], validator: MarcelValidator[A]) =
      this(form, decoder, validator, Nil)

    private val patchDraftKeys: Set[String] =
      patchFields.values.flatMap(_.definition.draftKeys).map(_.toString).toSet

    private val plainForm: SchemaForm =
      if patchFields.isEmpty then form
      else
        SchemaForm(
          form.entity.copy(
            fields = form.entity.fields.filterNot((name, _) => patchFields.contains(name)),
            fieldConstraints =
              form.entity.fieldConstraints.filterNot((name, _) => patchFields.contains(name))
          )
        )

    def parse(values: Map[String, String], locale: Locale): Either[List[ValidationError], A] =
      parseBound(values, Set.empty, Map.empty, locale)

    override private[marcel] def parseBound(
        drafts: Map[String, String],
        edited: Set[String],
        rows: Map[String, EditedRow],
        locale: Locale
    ): Either[List[ValidationError], A] =
      val patches = patchArgs.map { patchArg =>
        val row = rows.getOrElse(patchArg.argument, PatchArg.unbound(patchArg.argument))
        val changes = patchArg.fields.collect {
          case field if field.definition.draftKeys.exists(key => edited(key.toString)) =>
            field.shapeField -> form.coerceFieldIn(field.definition, drafts, locale)
        }
        changes.flatMap(_._2.left.toOption).flatten match
          case Nil =>
            val values = changes.collect { case (field, Right(value)) => field -> value }
            Right(patchArg.argument -> patchArg.patchJson(row.ref, values.toMap, row.seen))
          case errors => Left(errors)
      }
      val plainDrafts = drafts.filterNot((key, _) => patchDraftKeys.contains(key))
      decode(plainForm, plainDrafts, locale, patches)(using decoder, validator)

  def apply[A](using formSchema: FormSchema[A]): SchemaForm =
    formSchema.form

  given entity[A](using entityDef: EntityDef[A]): FormSchema[A] with
    def form: SchemaForm =
      SchemaForm.fromEntityDef(entityDef)
    def parse(values: Map[String, String], locale: Locale): Either[List[ValidationError], A] =
      decode(form, values, locale, Nil)(using entityDef.decoder, entityDef.validator)

  private def decode[A](
      form: SchemaForm,
      values: Map[String, String],
      locale: Locale,
      patches: List[Either[List[ValidationError], (String, Json)]]
  )(using
      decoder: Decoder[A],
      validator: MarcelValidator[A]
  ): Either[List[ValidationError], A] =
    val patchErrors = patches.flatMap(_.left.toOption).flatten
    form.coerce(values, locale) match
      case Left(errors) => Left(patchErrors ++ errors)
      case Right(_) if patchErrors.nonEmpty => Left(patchErrors)
      case Right(jsonFields) =>
        val patchFields = patches.flatMap(_.toOption)
        decoder.decodeJson(Json.fromFields(jsonFields ++ patchFields)) match
          case Left(failure) =>
            val invalid = ValidationCode.InvalidForm
            Left(List(ValidationError.Form(invalid, invalid.message, Some(failure.getMessage))))
          case Right(value) =>
            validator.validate(value) match
              case Nil => Right(value)
              case errors => Left(errors)

  private[marcel] inline def fromProduct[A](using
      mirror: Mirror.ProductOf[A],
      decoder: Decoder[A],
      validator: MarcelValidator[A]
  ): FormSchema[A] =
    val args = argsOf[mirror.MirroredElemLabels, mirror.MirroredElemTypes]
    val fields =
      args.plain ++ args.patches.flatMap(_.fields.map(field => field.path -> field.formField))
    val entity = SchemaEntityDoc(
      name = EntityName(lowerFirst(constValue[mirror.MirroredLabel].toString)),
      version = Version(1),
      fields = fields.map((name, field) => name -> field.fieldDef(required = true)).toMap,
      fieldConstraints = fields.collect {
        case (name, field) if field.constraints.nonEmpty => name -> field.constraints
      }.toMap
    )
    Impl(SchemaForm(entity), decoder, validator, args.patches)

  private[marcel] final case class Args(
      plain: List[(String, FormField[?])],
      patches: List[PatchArg]
  )

  private inline def argsOf[Labels <: Tuple, Types <: Tuple]: Args =
    inline (erasedValue[Labels], erasedValue[Types]) match
      case (_: EmptyTuple, _: EmptyTuple) =>
        Args(Nil, Nil)
      case (_: (label *: labelsTail), _: (fieldType *: typesTail)) =>
        val name = constValue[label].toString
        val tail = argsOf[labelsTail, typesTail]
        inline erasedValue[fieldType] match
          case _: Patch[shape] =>
            val schema = summonInline[PatchSchema[shape]]
            tail.copy(patches =
              PatchArg(name, schema, shapeFields[shape](schema, name)) :: tail.patches
            )
          case _ => tail.copy(plain = (name -> summonInline[FormField[fieldType]]) :: tail.plain)

  private inline def shapeFields[S](
      schema: PatchSchema[S],
      argument: String
  ): List[PatchArg.Field[?]] =
    summonFrom { case shape: Mirror.ProductOf[S] =>
      shapeFieldsOf[S, shape.MirroredElemLabels, shape.MirroredElemTypes](schema, argument)
    }

  private inline def shapeFieldsOf[S, Labels <: Tuple, Types <: Tuple](
      schema: PatchSchema[S],
      argument: String
  ): List[PatchArg.Field[?]] =
    inline (erasedValue[Labels], erasedValue[Types]) match
      case (_: EmptyTuple, _: EmptyTuple) =>
        Nil
      case (_: (label *: labelsTail), _: (fieldType *: typesTail)) =>
        val name = constValue[label].toString
        PatchArg.field(schema, argument, name, summonInline[FormField[fieldType]]) ::
          shapeFieldsOf[S, labelsTail, typesTail](schema, argument)

  private def lowerFirst(value: String): String =
    value.headOption match
      case None => value
      case Some(head) => head.toLower.toString + value.drop(1)

trait LowPriorityFormSchema:
  // Keep the validator contextual so a custom given wins.
  inline given product[A](using
      mirror: Mirror.ProductOf[A],
      decoder: Decoder[A],
      validator: MarcelValidator[A]
  ): FormSchema[A] =
    FormSchema.fromProduct[A]
