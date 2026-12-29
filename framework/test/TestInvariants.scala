package marcel.test

import marcel.core.EntityDef
import marcel.read.RowGrouping
import marcel.rules.{CompiledInvariant, InvariantEntry, InvariantSet}

object TestInvariants:
  /** A set that checks nothing and has these groupings of the rows of `entity`. */
  def grouping[A](entity: EntityDef[A], groupings: RowGrouping[?]*): InvariantSet =
    val invariants = groupings.toList.map(grouping =>
      new CompiledInvariant[A](
        kind = "test",
        checkKeys = (_, _) => None,
        checkAll = _ => None,
        grouping = Some(grouping),
        parentTrigger = None,
        rowDeps = Nil,
        recheckAllOn = Set.empty,
        message = None
      )
    )
    new InvariantSet(List(new InvariantEntry(entity, invariants)))
