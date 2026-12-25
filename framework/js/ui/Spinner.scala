package marcel.ui

import marcel.i18n.{t, FrameworkCopy}
import tyrian.*
import tyrian.Html.*

enum SpinnerSize:
  case Sm, Md, Lg

/** CSS-only loading spinner. Sized via `SpinnerSize`; color tied to the primary token. A command
  * form's submit button is `FormUi.submitButton`, which already shows it; compose it with `Button`
  * yourself only for another async action:
  *
  * ```scala
  * Button(disabled = m.isSyncing, busy = m.isSyncing, onClick = Some(Msg.SyncClicked))(
  *   if m.isSyncing then Spinner(size = SpinnerSize.Sm, cls = "mr-2") else Html.empty,
  *   text("Sync")
  * )
  * ```
  */
object Spinner:
  private def sizeClass(s: SpinnerSize): String = s match
    case SpinnerSize.Sm => "h-4 w-4 border-2"
    case SpinnerSize.Md => "h-6 w-6 border-2"
    case SpinnerSize.Lg => "h-10 w-10 border-[3px]"

  def apply[M](
      size: SpinnerSize = SpinnerSize.Md,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    val classes =
      s"inline-block animate-spin rounded-full border-muted border-t-primary ${sizeClass(size)} $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("role", "status"),
        attribute("aria-label", t(FrameworkCopy.loading))
      ) ++ attrs)*
    )()
