package marcel.policy

import marcel.entity.User
import marcel.macros.PageTiersMacro

/** Every `Page` case declares exactly one tier, checked by `PageTiers.derived`.
  *
  * {{{
  * enum Page[+M]:
  *   case Home(model: HomePage.Model) extends Page[HomePage.Model], PublicPage
  *   case Board(model: BoardPage.Model) extends Page[BoardPage.Model], AuthedPage
  * }}}
  *
  * Public pages receive the synchronized [[Viewer]] and application context. An anonymous cache may
  * paint historical public content before validation. Protected pages wait for a current
  * server-validated admitted `User`; cached rows or viewers never open that gate.
  */
trait PublicPage

/** Protected pages receive an admitted `User` directly from the current authorized view. */
trait AuthedPage

/** Who is looking at a public page. Public pages render for everyone, but often want to adapt
  * ("Sign in" vs "My account"), so they receive the resolved viewer instead of `Option[User]`.
  */
enum Viewer:
  case Anonymous
  case LoggedIn(user: User)

  /** The verified user, when logged in. For code paths shared with command `canRun` checks. */
  def actor: Option[User] = this match
    case Viewer.Anonymous => None
    case Viewer.LoggedIn(u) => Some(u)

/** Compile-time-validated auth tiering for a sealed `Page` type. Obtain via
  * `PageTiers.derived[Page[Any]]` — the macro walks the sealed children and aborts compilation when
  * a case declares no tier (or both), so "forgot to flag the page" is unrepresentable.
  */
trait PageTiers[Page]:
  /** True when this page case extends [[AuthedPage]]. Total: `derived` proved every case carries
    * exactly one marker.
    */
  def isAuthed(page: Page): Boolean

object PageTiers:
  inline def derived[Page]: PageTiers[Page] = ${ PageTiersMacro.derivedImpl[Page] }

  /** Runtime carrier built by the macro after validation. Not for app code: calling this directly
    * skips the exhaustiveness check that makes the tier declaration trustworthy.
    */
  def unsafe[Page](): PageTiers[Page] = new PageTiers[Page]:
    def isAuthed(page: Page): Boolean = page.isInstanceOf[AuthedPage]
