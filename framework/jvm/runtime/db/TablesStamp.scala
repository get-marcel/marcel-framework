package marcel.runtime.db

import marcel.core.{EntityName, FrameworkFieldNames}
import marcel.evolution.SchemaEvolutionStep
import marcel.read.ColumnForm

import cats.syntax.all.*
import io.circe.parser.{decode, parse}
import io.circe.{Codec, Decoder, Encoder, Json}

/** What the entity tables depend on besides the log. Code with an equal stamp computes the same
  * tables from one log, except where `docs/adr/0006-database-copy.md` and
  * `docs/adr/0008-framework-rows.md` say that a stamp does not see a change. `evolutions` has the
  * steps of each schema evolution, in the order they apply, and `entities` every entity that the
  * schema declares.
  */
private[marcel] final case class TablesStamp(
    storedSamples: StoredSamples,
    evolutions: Map[EntityName, List[List[TablesStamp.Step]]],
    entities: Map[EntityName, TablesStamp.Entity]
) derives Codec.AsObject:
  def evolutionsOf(entity: EntityName): List[List[TablesStamp.Step]] =
    evolutions.getOrElse(entity, Nil)

  def tableOf(entity: EntityName): Option[TablesStamp.Table] = entities.get(entity).flatMap(_.table)

  def hasTable(entity: EntityName): Boolean = tableOf(entity).isDefined

private[marcel] object TablesStamp:
  /** What a replay adds to a row, and the entity's table unless it is `@ephemeral`. */
  final case class Entity(
      frameworkFields: Option[FrameworkFieldNames],
      defaults: Map[String, WrittenJson],
      table: Option[Table]
  )

  /** `code` is what computes the columns of the table from a record, and `forms` tells how to read
    * the record back from them.
    */
  final case class Table(
      shape: Digest[Digest.Shape],
      code: Digest[Digest.Code],
      forms: Map[String, ColumnForm]
  )

  /** A [[SchemaEvolutionStep]], with a digest in place of its function. */
  enum Step:
    case AddField(name: String, default: WrittenJson)
    case RemoveField(name: String)
    case RenameField(from: String, to: String)
    case TransformField(name: String, code: Digest[Digest.Code])
    case Custom(code: Digest[Digest.Code])

    /** Equal for two steps that differ at most in the code of their function. */
    def declaration: Step = this match
      case TransformField(name, _) => TransformField(name, Digest.of())
      case Custom(_) => Custom(Digest.of())
      case fixed => fixed

  object Step:
    /** `code` is what the migration that declares the step can run. */
    def of(step: SchemaEvolutionStep, code: Digest[Digest.Code]): Step = step match
      case SchemaEvolutionStep.AddField(name, default) => AddField(name, WrittenJson(default))
      case SchemaEvolutionStep.RemoveField(name) => RemoveField(name)
      case SchemaEvolutionStep.RenameField(from, to) => RenameField(from, to)
      case SchemaEvolutionStep.TransformField(name, _) => TransformField(name, code)
      case SchemaEvolutionStep.Custom(_) => Custom(code)

  /** JSON as it was written: `1` and `1.0` are equal as [[Json]], but not here. */
  opaque type WrittenJson = String

  object WrittenJson:
    def apply(json: Json): WrittenJson = json.noSpaces

    extension (written: WrittenJson)
      def json: Json = parse(written).valueOr(error =>
        throw IllegalStateException(s"a stamp holds no JSON: ${error.message}")
      )

    given Encoder[WrittenJson] = Encoder.encodeString
    given Decoder[WrittenJson] =
      Decoder.decodeString.emap(text => parse(text).bimap(_.message, WrittenJson(_)))

  private given Codec[FrameworkFieldNames] = Codec.AsObject.derived
  private given Codec[Step] = Codec.AsObject.derived
  private given Codec[Table] = Codec.AsObject.derived
  private given Codec[Entity] = Codec.AsObject.derived

  /** None also for a stamp in the form that another version of the framework writes. */
  given Decoder[Option[TablesStamp]] =
    Decoder.decodeOption[TablesStamp].handleErrorWith(_ => Decoder.const(None))

  def read(text: String): Option[TablesStamp] = decode[Option[TablesStamp]](text).toOption.flatten
