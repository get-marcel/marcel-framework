package marcel.policy

import marcel.codec.*

import cats.Order
import io.circe.{Decoder, Encoder}
import marcel.i18n.{EnumCopy, Messages, Translated, requireManifestField}

import scala.annotation.{implicitNotFound, targetName}

/** A coarse, app-global permission held on `User.scopes`.
  *
  * The constructor is `private[marcel]`: app code never builds a `PermissionScope` from a string.
  * Apps declare a sealed scope catalog instead (`enum AppScope extends MarcelScope derives
  * ScopeRegistry`, with its `EnumCopy` in `app.Copy`) and pass the enum cases directly to
  * `requireScope` / `has` / grant calls; the wire value is the case name.
  */
final case class PermissionScope private[marcel] (value: String) extends AnyVal

object PermissionScope:
  given Encoder[PermissionScope] = Encoder[String].contramap(_.value)
  given Decoder[PermissionScope] = Decoder[String].map(PermissionScope.apply)
  given Ordering[PermissionScope] = Ordering.by(_.value)
  given Order[PermissionScope] = Order.by(_.value)

  /** Framework-reserved scope that gates the framework's `/__marcel/admin/` routes. Their payloads
    * can contain app data, so "any logged-in user" is not enough; the actor's `User.scopes` must
    * hold this scope.
    *
    * The `marcel` prefix is reserved for framework scopes — an app enum case whose wire name
    * collides fails at boot. Granting it from app code requires a `ScopeGrantingHandler` whose
    * budget explicitly names it; the recommended path remains a seed migration.
    */
  val MarcelAdmin: PermissionScope = PermissionScope("marcel:admin")

  /** Every framework-reserved scope. App registries are merged with this set at boot. */
  val frameworkScopes: Set[PermissionScope] = Set(MarcelAdmin)

/** Marker for an app's sealed scope catalog. Declared once per app:
  *
  * {{{
  * object AppAccess:
  *   import app.Copy.given
  *
  *   enum AppScope extends MarcelScope derives ScopeRegistry:
  *     case ViewProjects, ManageProjects, ManageMembers
  *
  * object Copy:
  *   given appScope: EnumCopy[AppAccess.AppScope] = enumCopy[AppAccess.AppScope]
  *   val definitions = CopyCatalog.complete[Schema](appScope)
  * }}}
  *
  * The wire value is the enum case name, verbatim (`AppScope.ManageProjects` → `"ManageProjects"`
  * in the log) — no string literal anywhere in app code. Renaming a case renames the stored value;
  * historical grants of the old name are grandfathered on replay (inert, WARN at boot) since no
  * enum case can reference them anymore.
  */
trait MarcelScope extends Product:
  /** The wire-level scope. App code rarely needs this — `requireScope`, `has`, and grant calls all
    * accept the enum case directly.
    */
  final def permission: PermissionScope = PermissionScope(productPrefix)

/** The app's complete scope catalog, derived from its `MarcelScope` enum (`derives ScopeRegistry`).
  * The writer rejects grants of scopes outside the registry; boot validates the catalog against
  * framework-reserved names. The phantom `T` ties the given to the app's enum so
  * `summon[ScopeRegistry[AppScope]]` is unambiguous.
  */
final class ScopeRegistry[T] private (enumCopy: Option[EnumCopy[? <: MarcelScope]]):
  val appScopes: Set[PermissionScope] =
    enumCopy.toList.flatMap(_.cases.map(_.permission)).toSet

  /** App scopes plus the framework-reserved ones — the set the writer validates grants against. */
  val all: Set[PermissionScope] = appScopes ++ PermissionScope.frameworkScopes

  def contains(scope: PermissionScope): Boolean = all.contains(scope)

  /** Every app scope, in enum declaration order, with its `EnumCopy` label in `messages`' locale.
    * Framework-reserved scopes have no label and are left out.
    */
  def labels(messages: Messages): List[ScopeLabel] =
    enumCopy.toList.flatMap(declared => labelsIn(declared, messages))

  /** Erase the phantom for runtime plumbing (`RuntimeOptions.scopeRegistry`). */
  def erased: ScopeRegistry[Any] = new ScopeRegistry[Any](enumCopy)

  private def labelsIn[E <: MarcelScope](
      declared: EnumCopy[E],
      messages: Messages
  ): List[ScopeLabel] =
    declared.cases.map(scope => ScopeLabel(scope.permission, messages.label(scope)(using declared)))

object ScopeRegistry:
  /** No app scopes declared (skeleton default). Framework scopes are always in `all`. */
  val empty: ScopeRegistry[Any] = new ScopeRegistry[Any](None)

  /** `derives ScopeRegistry` on the app's scope enum. Its `EnumCopy[T]` must be a field of
    * `app.Copy`, imported where the enum is declared; one found anywhere else is a compile error.
    */
  inline def derived[T <: MarcelScope](using
      @implicitNotFound(
        "${T} derives ScopeRegistry, which needs its EnumCopy to label roles. Declare " +
          "`given appScope: EnumCopy[${T}] = enumCopy[${T}]` in app.Copy, list it in " +
          "`definitions`, and add `import app.Copy.given` to the file that declares ${T}."
      ) inline copy: EnumCopy[T]
  ): ScopeRegistry[T] =
    requireManifestField(copy, "derives ScopeRegistry")
    fromEnumCopy(copy)

  private[policy] def fromEnumCopy[T <: MarcelScope](enumCopy: EnumCopy[T]): ScopeRegistry[T] =
    new ScopeRegistry[T](Some(enumCopy))

/** An app scope with its `EnumCopy` label in one locale. */
final case class ScopeLabel(scope: PermissionScope, label: Translated)

final case class PermissionScopes(values: Set[PermissionScope]) derives MarcelCodec:
  def has(scope: PermissionScope): Boolean =
    values.contains(scope)

  def has(scope: MarcelScope): Boolean =
    has(scope.permission)

  def hasAny(scopes: PermissionScope*): Boolean =
    scopes.exists(has)

  @targetName("hasAnyMarcelScope")
  def hasAny(scopes: MarcelScope*): Boolean =
    scopes.exists(s => has(s.permission))

  def hasAll(scopes: PermissionScope*): Boolean =
    scopes.forall(has)

  @targetName("hasAllMarcelScope")
  def hasAll(scopes: MarcelScope*): Boolean =
    scopes.forall(s => has(s.permission))

  def grant(scopes: Iterable[PermissionScope]): PermissionScopes =
    copy(values = values ++ scopes)

  def revoke(scopes: Iterable[PermissionScope]): PermissionScopes =
    copy(values = values -- scopes)

object PermissionScopes:
  val empty: PermissionScopes = PermissionScopes(Set.empty)
