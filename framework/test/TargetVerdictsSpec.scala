package marcel.test

import marcel.core.*
import marcel.entity.*
import marcel.policy.{ReadPredicate, TargetVerdicts}
import marcel.test.TableRowsSpec.Note

import munit.FunSuite

class TargetVerdictsSpec extends FunSuite:
  private def ruleOf(field: String): ReadPredicate.ViaRef[Any, Unit, Note, Note] =
    ReadPredicate.ViaRef(
      field,
      _.parentId.map(_.toRef).toList,
      MarcelEntity.of[Note],
      ReadPredicate.always,
      ReadPredicate.RefArity.Optional
    )

  test("a verdict is held per rule and target, up to a number of targets"):
    val verdicts = TargetVerdicts()
    val (rule, equalRule) = (ruleOf("parentId"), ruleOf("parentId"))
    var evaluations = 0
    def ask(rule: ReadPredicate.ViaRef[?, ?, ?, ?], number: Int, answer: Boolean): Boolean =
      verdicts.of(rule, Ref(number.toString)) {
        evaluations += 1
        answer
      }
    assertEquals(ask(rule, 0, answer = true), true)
    assertEquals(ask(rule, 0, answer = false), true)
    assertEquals(ask(equalRule, 0, answer = false), false)
    assertEquals(evaluations, 2)
    (1 to TargetVerdicts.MaxHeld).foreach(ask(rule, _, answer = true))
    evaluations = 0
    assertEquals(ask(rule, 1, answer = false), true)
    assertEquals(ask(rule, TargetVerdicts.MaxHeld, answer = false), false)
    assertEquals(evaluations, 1)
