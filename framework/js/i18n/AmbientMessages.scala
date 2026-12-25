package marcel.i18n

private[i18n] trait AmbientMessages:
  /** The catalog installed when the call runs. Same eager-field rule as `t`. */
  inline given installedMessages: Messages = ${ ClientI18nMacro.messagesImpl }
