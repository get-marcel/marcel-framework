package marcel.cli.i18n

import marcel.i18n.Locale

/** Answers from a fixed table and records every group it was asked for. */
final class FakeTranslationProvider(
    answers: Map[I18nTranslationIdentity, TranslatedValue] = Map.empty,
    failure: Option[TranslationFailure] = None
) extends TranslationProvider[TranslationFile, I18nTranslationIdentity]:
  private val seen =
    scala.collection.mutable.ListBuffer
      .empty[TranslationGroup[TranslationFile, I18nTranslationIdentity]]

  def requests: List[List[TranslationWork[I18nTranslationIdentity]]] =
    seen.toList.map(_.work.toList)

  def run(
      groups: List[TranslationGroup[TranslationFile, I18nTranslationIdentity]],
      glossary: Glossary,
      locale: Locale
  ): TranslationRunResult[TranslationFile, I18nTranslationIdentity] =
    seen ++= groups
    TranslationRunResult(
      groups.map(group =>
        failure match
          case Some(runFailure) =>
            TranslationGroupResult(group.groupIdentity, Map.empty, List(runFailure))
          case None =>
            val translated = group.work.toList
              .flatMap(work => answers.get(work.identity).map(work.identity -> _))
              .toMap
            TranslationGroupResult(group.groupIdentity, translated, Nil)
      )
    )
