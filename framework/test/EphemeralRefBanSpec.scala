// Outside the `marcel` package on purpose: simulates app code declaring entities.
package apptest

import java.time.Instant

import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import munit.FunSuite

import scala.compiletime.testing.typeCheckErrors

/** Real fixtures the negative/positive snippets below reference. `EphCursor` is `@ephemeral`,
  * `DurRoom` is durable.
  */
object EphRefFixtures:
  @ephemeral
  case class EphCursor(
      id: RefTo[EphCursor],
      createdAt: Instant,
      updatedAt: Instant,
      x: Int
  ) extends Entity[EphCursor] derives MarcelCodec, MarcelEntity

  case class DurRoom(
      id: RefTo[DurRoom],
      createdAt: Instant,
      updatedAt: Instant,
      name: String
  ) extends Entity[DurRoom] derives MarcelCodec, MarcelEntity

/** Compile-time enforcement of the durable→ephemeral ref ban (`validateEphemeralRefs` in
  * `MarcelEntityMacro`): a durable entity may not hold a `RefTo` to an `@ephemeral` entity, because
  * the ephemeral target vanishes on restart and the ref would dangle. The reverse direction is
  * allowed. Single-line brace syntax because `typeCheckErrors` needs a statically known string and
  * indentation-sensitive parsing in a literal is brittle.
  */
class EphemeralRefBanSpec extends FunSuite:

  test("durable entity referencing an @ephemeral entity fails to compile, naming the field") {
    val errors = typeCheckErrors(
      """case class BadDur(id: RefTo[BadDur], createdAt: Instant, updatedAt: Instant, cursorId: RefTo[apptest.EphRefFixtures.EphCursor]) extends Entity[BadDur] derives MarcelCodec, MarcelEntity { def cursor: Option[apptest.EphRefFixtures.EphCursor] = None }"""
    )
    assert(
      errors.exists(e => e.message.contains("ephemeral") && e.message.contains("cursorId")),
      s"durable->ephemeral ref should fail naming the field and the ban, got: ${errors.map(_.message)}"
    )
  }

  test("control: durable entity referencing a durable entity compiles") {
    val errors = typeCheckErrors(
      """case class GoodDur(id: RefTo[GoodDur], createdAt: Instant, updatedAt: Instant, roomId: RefTo[apptest.EphRefFixtures.DurRoom]) extends Entity[GoodDur] derives MarcelCodec, MarcelEntity { def room: Option[apptest.EphRefFixtures.DurRoom] = None }"""
    )
    assertEquals(errors.map(_.message), Nil)
  }

  test("reverse direction: an @ephemeral entity may reference a durable entity") {
    val errors = typeCheckErrors(
      """@ephemeral case class GoodEph(id: RefTo[GoodEph], createdAt: Instant, updatedAt: Instant, roomId: RefTo[apptest.EphRefFixtures.DurRoom]) extends Entity[GoodEph] derives MarcelCodec, MarcelEntity { def room: Option[apptest.EphRefFixtures.DurRoom] = None }"""
    )
    assertEquals(errors.map(_.message), Nil)
  }
