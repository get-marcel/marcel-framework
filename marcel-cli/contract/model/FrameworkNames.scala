package marcel.cli.contract.model

import ImportedName.{of, termBeside}

/** Framework declarations the CLI locates by class, so moving one fails the CLI build; `Term`
  * packages are checked by `FrameworkTypesConformanceSuite`.
  */
private[cli] object FrameworkNames:
  val Entity: ImportedName = of(classOf[marcel.core.Entity[?]])
  val EntityName: ImportedName = of(marcel.core.EntityName.getClass)
  val OperationError: ImportedName = of(classOf[marcel.core.OperationError])

  val MarcelCodec: ImportedName = of(classOf[marcel.codec.MarcelCodec[?]])

  val MarcelEntity: ImportedName = of(classOf[marcel.entity.MarcelEntity[?]])
  val StoredFileRef: ImportedName = of(marcel.entity.StoredFileRef.getClass)
  val Patch: ImportedName = of(classOf[marcel.entity.Patch[?]])
  val User: ImportedName = of(classOf[marcel.entity.User])

  val FileContent: ImportedName = of(classOf[marcel.forms.FileContent])

  val DateInterval: ImportedName = of(marcel.values.DateInterval.getClass)
  val DateTimeInterval: ImportedName = of(classOf[marcel.values.DateTimeInterval])
  val HexColor: ImportedName = of(marcel.values.HexColor.getClass)
  val MonthInterval: ImportedName = of(marcel.values.MonthInterval.getClass)
  val NonEmptyString: ImportedName = of(marcel.values.NonEmptyString.getClass)
  val NonNegativeDuration: ImportedName = of(marcel.values.NonNegativeDuration.getClass)
  val PositiveDuration: ImportedName = of(marcel.values.PositiveDuration.getClass)
  val TimeOfDayInterval: ImportedName = of(classOf[marcel.values.TimeOfDayInterval])
  val YearWeek: ImportedName = of(classOf[marcel.values.YearWeek])

  val AccessRule: ImportedName = of(classOf[marcel.policy.AccessRule[?, ?, ?, ?]])
  val EntityPolicyRegistry: ImportedName = of(classOf[marcel.policy.EntityPolicyRegistry])
  val Viewer: ImportedName = of(classOf[marcel.policy.Viewer])

  val LiveQuerySpec: ImportedName = of(classOf[marcel.read.LiveQuerySpec[?, ?, ?, ?, ?]])

  val TemporalRule: ImportedName = of(classOf[marcel.rules.TemporalRule[?]])

  val AsyncWriteScope: ImportedName = of(classOf[marcel.async.AsyncWriteScope])

  val Clock: ImportedName = of(classOf[marcel.effects.Clock])

  val LiveQueryHandler: ImportedName =
    of(classOf[marcel.handlers.LiveQueryHandler[?, ?, ?, ?, ?]])

  // Terms have no JVM class, so check their packages in TASTy.
  enum Term(neighbor: Class[?]):
    case draft extends Term(classOf[marcel.rules.Transitions[?, ?]])

    def imported: ImportedName = termBeside(neighbor, toString)
