package marcel.cli.contract.model

/** Framework types a contract spells `marcel.<Name>`, so no app namesake matches. */
enum QualifiedFrameworkType(declaration: ImportedName, member: Option[String] = None):
  case HexColor extends QualifiedFrameworkType(FrameworkNames.HexColor)
  case YearWeek extends QualifiedFrameworkType(FrameworkNames.YearWeek)
  case PositiveDuration extends QualifiedFrameworkType(FrameworkNames.PositiveDuration)
  case NonNegativeDuration extends QualifiedFrameworkType(FrameworkNames.NonNegativeDuration)
  case DateTimeInterval extends QualifiedFrameworkType(FrameworkNames.DateTimeInterval)
  case InclusiveDateInterval
      extends QualifiedFrameworkType(FrameworkNames.DateInterval, Some("Inclusive"))
  case ExclusiveDateInterval
      extends QualifiedFrameworkType(FrameworkNames.DateInterval, Some("Exclusive"))
  case InclusiveMonthInterval
      extends QualifiedFrameworkType(FrameworkNames.MonthInterval, Some("Inclusive"))
  case ExclusiveMonthInterval
      extends QualifiedFrameworkType(FrameworkNames.MonthInterval, Some("Exclusive"))
  case TimeOfDayInterval extends QualifiedFrameworkType(FrameworkNames.TimeOfDayInterval)
  case StoredFileRef extends QualifiedFrameworkType(FrameworkNames.StoredFileRef)
  case FileContent extends QualifiedFrameworkType(FrameworkNames.FileContent)
  case Patch extends QualifiedFrameworkType(FrameworkNames.Patch)

  private def memberSuffix: String = member.fold("")(name => s".$name")

  def contractName: String = s"marcel.${declaration.name}$memberSuffix"

  /** Fully qualified name scaffolded source spells, e.g. `marcel.values.HexColor`. */
  def sourceName: String = s"${declaration.sourcePath}$memberSuffix"
