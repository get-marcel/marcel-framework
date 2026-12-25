package marcel.cli.contract.load

import io.circe.{Json, JsonObject}
import io.circe.parser.parse
import marcel.cli.contract.model.ContractDocument

import scala.annotation.tailrec

private[cli] object ContractUpgrade:
  // Keyed by the schema version each step upgrades from.
  private val steps: Map[Int, Json => Json] = Map(10 -> fromV10, 11 -> fromV11, 12 -> identity)
  // A schema bump fails here until a new upgrade step exists.
  private val UpgradedVersion: ContractDocument.CurrentSchemaVersion.type = 13

  /** The current-version text of a parsable contract in an older schema version; any other text
    * unchanged. A v10 object that already has an `anchor` keeps its `anchorField`, which the
    * current schema rejects. A v11 use case of type `query` reads as `external-query`. Only the
    * version of a v12 contract changes.
    */
  def current(raw: String): String =
    parse(raw).toOption
      .flatMap(json => schemaVersion(json).filter(steps.contains).map(upgraded(json, _)))
      .fold(raw)(_.noSpaces)

  @tailrec
  private def upgraded(json: Json, version: Int): Json =
    if version == UpgradedVersion then json
    else
      val next = steps(version)(json).mapObject(_.add("schemaVersion", Json.fromInt(version + 1)))
      upgraded(next, version + 1)

  private def schemaVersion(json: Json): Option[Int] =
    json.hcursor.downField("schemaVersion").focus.flatMap(_.asNumber).flatMap(_.toInt)

  private def fromV10(json: Json): Json =
    json.arrayOrObject(
      json,
      values => Json.fromValues(values.map(fromV10)),
      members =>
        val hasAnchor = members.contains("anchor")
        Json.fromJsonObject(
          JsonObject.fromIterable(members.toList.map(upgradedV10Member(_, _, hasAnchor)))
        )
    )

  private def upgradedV10Member(key: String, value: Json, hasAnchor: Boolean): (String, Json) =
    key match
      // A field default is app data, never contract vocabulary.
      case "default" => key -> value
      case "kind" if value.asString.contains("time") => key -> Json.fromString("timeofday")
      case "anchorField" if !hasAnchor => "anchor" -> Json.obj("field" -> value)
      case _ => key -> fromV10(value)

  private def fromV11(v11: Json): Json =
    v11.mapObject(updated(_, "domains", eachElement(_.mapObject(updated(_, "cases", eachCase)))))

  private def eachCase(cases: Json): Json =
    eachElement(_.mapObject { useCase =>
      val typed =
        if useCase("type").contains(Json.fromString("query")) then
          useCase.add("type", Json.fromString("external-query"))
        else useCase
      updated(typed, "subcases", eachCase)
    })(cases)

  private def updated(members: JsonObject, key: String, transform: Json => Json): JsonObject =
    members(key).fold(members)(value => members.add(key, transform(value)))

  private def eachElement(transform: Json => Json)(json: Json): Json =
    json.asArray.fold(json)(values => Json.fromValues(values.map(transform)))
