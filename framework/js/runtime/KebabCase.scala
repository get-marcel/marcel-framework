package marcel.runtime

private[marcel] object KebabCase:
  def fromClassName(className: String): String =
    val declaration = className.stripSuffix("$").split('.').last
    val words = declaration.split('$').toList.filter(_.nonEmpty).map(splitWords)
    words.mkString("-")

  private def splitWords(declaration: String): String =
    declaration.zipWithIndex.map { (character, index) =>
      if startsWord(declaration, character, index) then s"-${character.toLower}"
      else character.toLower.toString
    }.mkString

  private def startsWord(declaration: String, character: Char, index: Int): Boolean =
    character.isUpper && index > 0 && (
      !declaration(index - 1).isUpper || declaration.lift(index + 1).exists(_.isLower)
    )
