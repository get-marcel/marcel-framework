package marcel.handlers

/** Compile-time evidence that the app's `handlers` tuple satisfies the framework's command/handler
  * naming convention:
  *
  *   - The args+spec class is `<X>Command` (e.g. `CreateItemCommand`).
  *   - The matching handler class/object is `<X>Handler` (e.g. `CreateItemHandler`) — NOT
  *     `<X>CommandHandler`.
  *
  * The naming rule alone enforces handler uniqueness statically — two distinct handlers for the
  * same spec would have the same conventional name, which Scala disallows.
  *
  * Summoned by `MarcelApp[S, AuthContext, CPorts, EPorts, H <: Tuple]` at subclass elaboration.
  * Apps with no handlers default to `H = EmptyTuple`, which the lint trivially accepts.
  *
  * Anonymous handlers (e.g. results of `pureHandler(spec)`) appear in the tuple with the static
  * type `CommandHandler[S, Any, A]` rather than a named subclass. The macro skips those entries —
  * the convention only applies to named handler objects/classes.
  */
trait HandlersConvention[S, Ports, H]

object HandlersConvention:
  /** Empty tuple is conventional by definition — short-circuit so the macro is only invoked when
    * there's something to check. Without this, `MarcelApp[Schema, Ports]` (default H = EmptyTuple)
    * would still summon the macro for no reason.
    */
  given empty[S, Ports]: HandlersConvention[S, Ports, EmptyTuple] =
    new HandlersConvention[S, Ports, EmptyTuple] {}

  inline given derived[S, Ports, H <: NonEmptyTuple]: HandlersConvention[S, Ports, H] =
    ${ HandlersConventionMacro.deriveImpl[S, Ports, H] }
