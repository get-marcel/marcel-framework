package marcel.i18n

object TestMessages:
  def text(source: String, args: (String, ArgValue)*): Message =
    Message.Text(source, Message.argMap(args))

  def plural(count: Long, one: String, other: String, args: (String, ArgValue)*): Message =
    Message.Plural(count, one, other, Message.argMap(args))

  def inContext(context: String, message: Message): Message = message match
    case text: Message.Text => text.copy(context = Some(context))
    case plural: Message.Plural => plural.copy(context = Some(context))
