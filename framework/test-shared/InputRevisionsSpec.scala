package marcel.test

import marcel.sync.{InputRevision, InputRevisions}
import munit.FunSuite

class InputRevisionsSpec extends FunSuite:
  test("replacing one field changes only its control identity"):
    val initial = InputRevisions()
    val replaced = initial.replace("requiredDate")
    assertNotEquals(
      replaced.current("requiredDate").toString,
      initial.current("requiredDate").toString
    )
    assertEquals(replaced.current("optionalDate"), initial.current("optionalDate"))
    val replacedAgain = replaced.replace("requiredDate")
    assertNotEquals(replacedAgain.current("requiredDate"), replaced.current("requiredDate"))
    assertNotEquals(replacedAgain.current("requiredDate"), initial.current("requiredDate"))

  test("reset replaces every field identity including unobserved fields and a second reset"):
    val initial = InputRevisions()
    val replaced = initial.replace("requiredDate")
    val reset = replaced.reset
    val resetAgain = reset.reset
    for field <- List("requiredDate", "unobservedDate") do
      assertNotEquals(reset.current(field).toString, replaced.current(field).toString)
      assertNotEquals(resetAgain.current(field), reset.current(field))
      assertNotEquals(resetAgain.current(field), initial.current(field))
    assertNotEquals(
      initial.replace("requiredDate").current("requiredDate").toString,
      initial.reset.current("requiredDate").toString
    )

  test("a standalone replacement remains distinct across repeated replacements"):
    val initial = InputRevision()
    val replaced = initial.next
    val replacedAgain = replaced.next
    assertNotEquals(replaced.toString, initial.toString)
    assertNotEquals(replacedAgain.toString, replaced.toString)
    assertNotEquals(replacedAgain, initial)
