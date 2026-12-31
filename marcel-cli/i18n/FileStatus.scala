package marcel.cli.i18n

import marcel.cli.report.Diagnostic

/** Absence and decode failure have different recovery semantics. */
enum FileStatus[+A]:
  case Absent

  /** Carries the single diagnostic for an unreadable file. */
  case Invalid(issue: Diagnostic)

  case Loaded(value: A)
