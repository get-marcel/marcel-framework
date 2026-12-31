package marcel.cli.i18n

import marcel.cli.report.Diagnostic

/** A translation file as read. `marcel i18n sync` may create an absent one. */
enum FileStatus[+A]:
  case Absent
  case Invalid(issue: Diagnostic)
  case Loaded(value: A)
