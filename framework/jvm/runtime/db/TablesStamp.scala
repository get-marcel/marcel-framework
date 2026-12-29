package marcel.runtime.db

import marcel.core.{EntityName, FrameworkFieldNames}

import io.circe.{Codec, Json}

/** What the entity tables depend on besides the log. Equal for code that computes the same tables
  * from one log. `evolutions` has the steps of each schema evolution, in the order they apply.
  */
private[marcel] final case class TablesStamp(
    libraries: String,
    evolutions: Map[EntityName, List[List[String]]],
    tables: Map[EntityName, TablesStamp.Table]
) derives Codec.AsObject

private[marcel] object TablesStamp:
  /** `shape` stands for the table and its indexes, and `code` for what computes its columns from a
    * row's JSON.
    */
  final case class Table(
      frameworkFields: Option[FrameworkFieldNames],
      defaults: Map[String, Json],
      shape: String,
      code: String
  )

  private given Codec[FrameworkFieldNames] = Codec.AsObject.derived
  private given Codec[Table] = Codec.AsObject.derived
