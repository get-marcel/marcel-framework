package marcel.codec

import io.circe.{Codec, DecodingFailure, HCursor, Json}
import io.circe.Decoder.Result
import scala.compiletime.{erasedValue, summonInline}
import scala.deriving.Mirror

/** Codec for a Scala 3 enum whose cases are parameterless singletons. Encodes each case as a plain
  * JSON string equal to its case name (e.g. `"User"`); decodes the same.
  *
  * Why this exists: the `MarcelEntity` macro maps any Scala 3 enum field to `FieldDef.Enum(values =
  * <case names>)`, which expects a JSON string on the wire. Circe's default sum-type derivation
  * (`derives Codec.AsObject`) emits tagged objects (`{"User": {}}`) instead, and structural
  * validation rejects that at write time. `EnumCodec` is the right shape — and the boot self-check
  * (`EntitySchemaCheck`) refuses to start an app whose enum field uses anything else.
  *
  * Two ways to use it. Prefer `derives` — it requires no companion boilerplate:
  *
  * {{{
  * enum Role derives EnumCodec:
  *   case Admin, Member, Guest
  * }}}
  *
  * Or build one manually if you need control over case names (renames, lowercase, etc.):
  *
  * {{{
  * enum Role:
  *   case Admin, Member, Guest
  *
  * object Role:
  *   given EnumCodec[Role] = EnumCodec.byName(Role.values)
  * }}}
  *
  * `EnumCodec[E]` extends `Codec[E]`, so wherever circe summons a `Codec[E]` (e.g. inside a
  * surrounding `derives Codec.AsObject` on the enclosing case class), the derived instance from the
  * enum's companion is found by subtype.
  */
trait EnumCodec[E] extends Codec[E]

object EnumCodec:

  /** Manual builder. `values` is the enum's compiler-generated `values: Array[E]`. */
  def byName[E <: scala.reflect.Enum](values: Array[E]): EnumCodec[E] =
    fromCases(values.toList)

  /** `derives EnumCodec` entry point. The macro path materializes the case singletons via
    * `summonInline[ValueOf[caseType]]` and hands them to `fromCases`. Works only for enums where
    * every case is parameterless (the only shape `FieldDef.Enum` describes anyway).
    */
  inline def derived[E <: scala.reflect.Enum](using m: Mirror.SumOf[E]): EnumCodec[E] =
    fromCases(summonCases[m.MirroredElemTypes, E])

  private inline def summonCases[T <: Tuple, E]: List[E] =
    inline erasedValue[T] match
      case _: EmptyTuple => Nil
      case _: (h *: t) =>
        summonInline[ValueOf[h]].value.asInstanceOf[E] :: summonCases[t, E]

  private def fromCases[E](cases: List[E]): EnumCodec[E] =
    val byString: Map[String, E] = cases.iterator.map(v => v.toString -> v).toMap
    val allowed: String = byString.keys.mkString(",")
    new EnumCodec[E]:
      def apply(e: E): Json = Json.fromString(e.toString)
      def apply(c: HCursor): Result[E] =
        c.as[String].flatMap { s =>
          byString
            .get(s)
            .toRight(
              DecodingFailure(s"unknown enum value: '$s'; expected one of $allowed", c.history)
            )
        }
