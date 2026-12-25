package marcel.test

import io.circe.Json
import marcel.sync.JsonMarkerSubstitution
import marcel.sync.JsonMarkerSubstitution.Marker

/** Direct tests for the shared marker walk — the one traversal both tempid substitution and the
  * scenario simulator's `ref(...)` sentinels ride. Client-facing semantics (lenient cron templates,
  * the BUG error, the simulator's refusal) live in the clients' own suites; this one pins the
  * walker's contract: both marker shapes, document order, the kept-node behavior on an unresolved
  * id, and the two blind spots (object keys, matched-node interiors).
  */
class JsonMarkerSubstitutionSpec extends munit.FunSuite:

  private val objectMarker = Marker.ObjectKey("$tempRef")
  private val prefixMarker = Marker.StringPrefix("$ref:")

  private def marked(id: String): Json = Json.obj("$tempRef" -> Json.fromString(id))

  private def resolveFrom(resolutions: Map[String, String])(id: String): Option[Json] =
    resolutions.get(id).map(Json.fromString)

  // --- the object marker ----------------------------------------------------

  test("an object marker is replaced by the resolved value, whole node at once"):
    val payload = Json.obj("parentId" -> marked("t-1"))
    assertEquals(
      JsonMarkerSubstitution.rewrite(
        payload,
        List(objectMarker),
        resolveFrom(Map("t-1" -> "ref-1"))
      ),
      (Json.obj("parentId" -> Json.fromString("ref-1")), Nil)
    )

  test("an object whose marker key is not a string does not match, and is descended into"):
    val payload = Json.obj(
      "$tempRef" -> Json.obj("nested" -> marked("t-1"))
    )
    val (rewritten, unresolved) = JsonMarkerSubstitution.rewrite(
      payload,
      List(objectMarker),
      resolveFrom(Map("t-1" -> "ref-1"))
    )
    assertEquals(unresolved, Nil)
    assertEquals(
      rewritten,
      Json.obj("$tempRef" -> Json.obj("nested" -> Json.fromString("ref-1")))
    )

  test("a matched node is not descended into: its interior is carrier syntax, not content"):
    val payload = Json.obj(
      "$tempRef" -> Json.fromString("outer"),
      "inner" -> marked("never-collected")
    )
    // The WHOLE object matches as 'outer'; 'never-collected' sits inside a matched node.
    assertEquals(JsonMarkerSubstitution.collect(payload, List(objectMarker)), List("outer"))

  // --- the string-prefix marker ---------------------------------------------

  test("a prefixed string is replaced; a string merely containing the prefix is untouched"):
    val payload = Json.obj(
      "professionalId" -> Json.fromString("$ref:ana"),
      "note" -> Json.fromString("see $ref:ana for details")
    )
    assertEquals(
      JsonMarkerSubstitution.rewrite(
        payload,
        List(prefixMarker),
        resolveFrom(Map("ana" -> "ref-ana"))
      ),
      (
        Json.obj(
          "professionalId" -> Json.fromString("ref-ana"),
          "note" -> Json.fromString("see $ref:ana for details")
        ),
        Nil
      )
    )

  test("a prefixed string running into prose matches as ONE whole id, never half-substituted"):
    val payload = Json.obj("note" -> Json.fromString("$ref:ana for details"))
    assertEquals(
      JsonMarkerSubstitution.rewrite(
        payload,
        List(prefixMarker),
        resolveFrom(Map("ana" -> "ref-ana"))
      ),
      (payload, List("ana for details"))
    )

  test("the bare prefix matches as the empty id"):
    assertEquals(
      JsonMarkerSubstitution.collect(Json.fromString("$ref:"), List(prefixMarker)),
      List("")
    )

  // --- the string-among marker ----------------------------------------------

  test("a string among the known ids is replaced; an unknown string never reports unresolved"):
    val payload = Json.obj(
      "parentId" -> Json.fromString("sentinel-1"),
      "name" -> Json.fromString("just a name")
    )
    assertEquals(
      JsonMarkerSubstitution.rewrite(
        payload,
        List(Marker.StringAmong(Set("sentinel-1"))),
        resolveFrom(Map("sentinel-1" -> "ref-1"))
      ),
      (
        Json.obj(
          "parentId" -> Json.fromString("ref-1"),
          "name" -> Json.fromString("just a name")
        ),
        Nil
      )
    )

  // --- composition (the tempid client's shape) --------------------------------

  test("disjoint markers rewrite in one walk: object form and known-string form together"):
    val payload = Json.obj(
      "structured" -> marked("t-1"),
      "plain" -> Json.fromString("t-1")
    )
    assertEquals(
      JsonMarkerSubstitution.rewrite(
        payload,
        List(objectMarker, Marker.StringAmong(Set("t-1"))),
        resolveFrom(Map("t-1" -> "ref-1"))
      ),
      (
        Json.obj(
          "structured" -> Json.fromString("ref-1"),
          "plain" -> Json.fromString("ref-1")
        ),
        Nil
      )
    )

  // --- unresolved semantics ----------------------------------------------------

  test("an unresolved node is kept exactly as it was, and its id reported"):
    val payload = Json.obj("parentId" -> marked("t-ghost"))
    assertEquals(
      JsonMarkerSubstitution.rewrite(payload, List(objectMarker), _ => None),
      (payload, List("t-ghost"))
    )

  test("unresolved ids come back in document order, repeats kept"):
    val payload = Json.obj(
      "first" -> Json.fromString("$ref:prof"),
      "second" -> Json.arr(Json.fromString("$ref:svc")),
      "third" -> Json.fromString("$ref:prof")
    )
    assertEquals(
      JsonMarkerSubstitution.rewrite(payload, List(prefixMarker), _ => None)._2,
      List("prof", "svc", "prof")
    )

  // --- traversal ---------------------------------------------------------------

  test("markers are reached inside nested objects and arrays"):
    val payload = Json.obj(
      "wrapper" -> Json.obj("serviceId" -> Json.fromString("$ref:corte")),
      "ids" -> Json.arr(marked("t-1"), Json.fromString("plain"))
    )
    assertEquals(
      JsonMarkerSubstitution.collect(payload, List(prefixMarker, objectMarker)),
      List("corte", "t-1")
    )

  test("a payload with no marker comes back identical, with nothing collected"):
    val payload = Json.obj(
      "name" -> Json.fromString("Ana"),
      "minutes" -> Json.fromInt(30),
      "tags" -> Json.arr(Json.fromString("vip")),
      "isActive" -> Json.True,
      "notes" -> Json.Null
    )
    assertEquals(
      JsonMarkerSubstitution.rewrite(payload, List(prefixMarker, objectMarker), _ => None),
      (payload, Nil)
    )

  test("object KEYS are never scanned or rewritten, only values"):
    val payload = Json.obj(
      "$ref:ana" -> Json.fromString("a value under a marker-shaped KEY"),
      "sentinel-1" -> Json.fromString("a value under a known-id KEY")
    )
    assertEquals(
      JsonMarkerSubstitution.rewrite(
        payload,
        List(prefixMarker, Marker.StringAmong(Set("sentinel-1"))),
        resolveFrom(Map("ana" -> "ref-ana", "sentinel-1" -> "ref-1"))
      ),
      (payload, Nil)
    )

  // --- collision between markers ------------------------------------------------

  test("the first matching marker wins when two could claim one node"):
    val payload = Json.fromString("$ref:collision")
    // Both markers match the same string; the prefix marker is listed first and extracts the
    // id, so the among-marker's whole-string id never surfaces.
    assertEquals(
      JsonMarkerSubstitution
        .rewrite(
          payload,
          List(prefixMarker, Marker.StringAmong(Set("$ref:collision"))),
          _ => None
        )
        ._2,
      List("collision")
    )
