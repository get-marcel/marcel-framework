package marcel.effects

import scala.quoted.*
import scala.reflect.ClassTag

/** Implementation of `PortSubstitution.derived`: walks the registry case class at compile time and
  * records, per field, the position and the JVM name of its declared type — the key a fake is bound
  * under. Each refusal below states its own reason where it is raised.
  *
  * Those refusals cannot be asserted with munit's `compileErrors`: a macro `errorAndAbort` raised
  * from a `compileErrors` snippet corrupts Bloop's incremental analysis for the whole module
  * instead of yielding a string, so an offending registry is compiled in a throwaway build.
  */
object PortSubstitutionMacro:

  def impl[Ports: Type](using q: Quotes): Expr[PortSubstitution[Ports]] =
    import q.reflect.*
    val tpe = TypeRepr.of[Ports].dealias
    val sym = tpe.typeSymbol

    val isPlainCaseClass =
      sym.isClassDef && sym.flags.is(Flags.Case) && (tpe match
        case AppliedType(_, _) => false
        case _ => true)

    if tpe =:= TypeRepr.of[Unit] then '{ PortSubstitution.noop[Ports] }
    else if !isPlainCaseClass then
      report.errorAndAbort(
        s"""PortSubstitution derivation error for ${tpe.show}:
           |  An app's ports registry must be a non-generic case class (one field per port), or
           |  Unit when the app has no ports. This shape is required to rebuild the registry with
           |  fakes in place of its ports; accepting another shape would let a scenario run reach a
           |  real external destination.
           |
           |  Fix: declare `case class Ports(<port>: <PortTrait>, ...)` and use that type as
           |  MarcelApp's registry parameter.
           |""".stripMargin
      )
    else
      val termParamLists = sym.primaryConstructor.paramSymss.filterNot(_.exists(_.isTypeParam))
      if termParamLists.sizeIs > 1 then
        report.errorAndAbort(
          s"""PortSubstitution derivation error in ${sym.name}:
             |  The ports registry has more than one constructor parameter list. Keep the
             |  registry a flat case class with a single parameter list (one field per port).
             |""".stripMargin
        )

      val fields = sym.caseFields.zipWithIndex
      // Every field must be a port. Refusing here is the whole point: a bang-less field is either
      // pure (not an effect) or an unwrapped destination that would escape substitution silently.
      fields.foreach((field, _) =>
        val fieldType = tpe.memberType(field).widenTermRefByName
        if !isPort(fieldType) then abortNotAPort(sym.name, field.name, fieldType)
        fieldType.dealias match
          case AppliedType(_, _) => abortParameterizedPort(sym.name, field.name, fieldType)
          case _ => ()
        val isNarrowedClock =
          fieldType.dealias <:< TypeRepr.of[Clock] && !(fieldType.dealias =:= TypeRepr.of[Clock])
        if isNarrowedClock then abortNarrowedClock(sym.name, field.name, fieldType)
        val isNarrowedRandom =
          fieldType.dealias <:< TypeRepr.of[Random] && !(fieldType.dealias =:= TypeRepr.of[Random])
        if isNarrowedRandom then abortNarrowedRandom(sym.name, field.name, fieldType)
      )

      // Two fields of one trait would silently share one installed fake; refuse while both field
      // names can still be said out loud.
      val fieldDeclaredTypes =
        sym.caseFields.map(field => field -> tpe.memberType(field).widenTermRefByName.dealias)
      fieldDeclaredTypes.zipWithIndex.foreach { case ((field, fieldType), index) =>
        fieldDeclaredTypes
          .take(index)
          .find((_, earlierType) => earlierType =:= fieldType)
          .foreach((earlierField, _) =>
            abortDuplicatePortType(sym.name, earlierField.name, field.name, fieldType)
          )
      }

      // Nothing to substitute in a registry with no fields at all; every other shape has ports.
      if fields.isEmpty then '{ PortSubstitution.noop[Ports] }
      else
        val registeredPorts = Expr.ofList(fields.map { (field, index) =>
          val portTypeName =
            runtimeNameOf(tpe.memberType(field).widenTermRefByName, sym.name, field.name)
          '{ RegisteredPort(${ Expr(field.name) }, $portTypeName, ${ Expr(index) }) }
        })

        val fnType = MethodType(List("ports", "fakeByFieldIndex"))(
          _ => List(TypeRepr.of[Ports], TypeRepr.of[Map[Int, Any]]),
          _ => TypeRepr.of[Ports]
        )
        val rebuild = Lambda(
          Symbol.spliceOwner,
          fnType,
          (method, args) =>
            rebuildBody[Ports](
              args(0).asInstanceOf[Term].asExprOf[Ports],
              args(1).asInstanceOf[Term].asExprOf[Map[Int, Any]]
            ).asTerm.changeOwner(method)
        )
        '{
          PortSubstitution.fromParts[Ports](
            $registeredPorts,
            ${ rebuild.asExprOf[(Ports, Map[Int, Any]) => Ports] }
          )
        }

  /** A port is a registry field whose DECLARED type exposes at least one public `_!` method — the
    * same structural test the tracing and operation-fence wrappers use.
    */
  private def isPort(using q: Quotes)(fieldType: q.reflect.TypeRepr): Boolean =
    EffectRewireMacro.publicBangs(fieldType).nonEmpty

  /** `EffectMacro.registryImpl`'s rule 4 states this same invariant at the `MarcelApp` declaration
    * site; keep the two messages aligned. Abstractness is left to `EffectRewire`, which refuses a
    * field it cannot subclass over these same registries.
    */
  private def abortNotAPort(using
      q: Quotes
  )(registryName: String, fieldName: String, fieldType: q.reflect.TypeRepr): Nothing =
    import q.reflect.*
    val portTrait = fieldName.take(1).toUpperCase + fieldName.drop(1) + "Port"
    report.errorAndAbort(
      s"""PortSubstitution derivation error in $registryName.$fieldName:
         |  A ports registry holds side-effecting PORTS only: a narrow trait with at least one
         |  public `_!` method. `$fieldName: ${fieldType.show}` exposes none, so nothing marks it
         |  as a way out of the app — it would take no fake under a scenario and no journal entry
         |  in a command.
         |
         |  Two ways to land here, with opposite fixes:
         |
         |  (a) The field is PURE — a config value, a formatter, a lookup table. Then it is not an
         |      effect and does not belong in this registry: pass it where it is used, or make it a
         |      constructor parameter of the port that needs it.
         |
         |  (b) The field IS effectful, but its type does not follow the `_!` convention — usually
         |      a third-party client you do not control. That is the dangerous case: it reaches the
         |      outside world while looking pure to every check the framework has. Wrap it in a
         |      port trait of your own and register the TRAIT:
         |
         |          trait $portTrait:
         |            def call_!(...)(using Capability): Either[PortFailure[Err], Out]
         |
         |          class Live$portTrait(client: ${fieldType.show}) extends $portTrait derives Effect:
         |            def call_!(...)(using Capability) = ...
         |
         |          case class $registryName($fieldName: $portTrait = Live$portTrait(...))
         |
         |      Choose `Capability` by two questions: does the call read or write, and may
         |      it happen twice?
         |
         |  See the `external-effect` skill for the full trait + Live + fake pattern.
         |""".stripMargin
    )

  /** Fakes are bound under the port's ERASED runtime class, so `withPort[X[A]]` would silently
    * satisfy an `X[B]` field through the rebuild's unchecked cast.
    */
  private def abortParameterizedPort(using
      q: Quotes
  )(registryName: String, fieldName: String, fieldType: q.reflect.TypeRepr): Nothing =
    import q.reflect.*
    val typeConstructorName = fieldType.dealias match
      case AppliedType(constructor, _) => constructor.typeSymbol.name
      case _ => fieldType.typeSymbol.name
    val portTrait = fieldName.take(1).toUpperCase + fieldName.drop(1) + "Port"
    report.errorAndAbort(
      s"""PortSubstitution derivation error in $registryName.$fieldName:
         |  A port is a concrete, NON-GENERIC trait — one trait per external destination.
         |  `$fieldName: ${fieldType.show}` is a parameterized type: fakes are installed under
         |  the port's erased runtime class, so every specialization of `$typeConstructorName`
         |  would share one installation key, and a fake installed for one would silently answer
         |  for all of them.
         |
         |  Fix: declare a dedicated non-generic port trait per destination and type the field
         |  with it, even when two destinations share a shape:
         |
         |      trait $portTrait:
         |        def call_!(...)(using Capability): Either[PortFailure[Err], Out]
         |
         |  Choose `Capability` by two questions: does the call read or write, and may it
         |  happen twice?
         |
         |  See the `external-effect` skill for the full trait + Live + fake pattern.
         |""".stripMargin
    )

  /** The simulator can only drive time through a field it can install its movable clock into, and
    * that installation is keyed `Clock` — a field declared as an implementation type would turn
    * every scenario boot into a missing-fake refusal whose suggested install can never succeed.
    */
  private def abortNarrowedClock(using
      q: Quotes
  )(registryName: String, fieldName: String, fieldType: q.reflect.TypeRepr): Nothing =
    import q.reflect.*
    report.errorAndAbort(
      s"""PortSubstitution derivation error in $registryName.$fieldName:
         |  The clock port must be declared as `Clock` exactly; `$fieldName: ${fieldType.show}`
         |  is a clock IMPLEMENTATION type. Under a scenario the simulator drives time by
         |  installing its own movable clock under the `Clock` key, and a field with a narrower
         |  declared type can never receive it — every scenario boot would be refused with
         |  nothing installable.
         |
         |  Fix: keep the implementation as the default VALUE, not as the field's type:
         |
         |      case class $registryName($fieldName: Clock = SystemClock)
         |""".stripMargin
    )

  private def abortNarrowedRandom(using
      q: Quotes
  )(registryName: String, fieldName: String, fieldType: q.reflect.TypeRepr): Nothing =
    import q.reflect.*
    report.errorAndAbort(
      s"""PortSubstitution derivation error in $registryName.$fieldName:
         |  The random port must be declared as `Random` exactly, not `${fieldType.show}`: the
         |  runtime and scenarios install their draws under the `Random` type.
         |
         |  Fix: keep the implementation as the default VALUE, not as the field's type:
         |
         |      case class $registryName($fieldName: Random = SecureRandomPort)
         |""".stripMargin
    )

  /** A fake is bound per port TYPE, so two same-typed fields would receive the very same instance
    * and one interleaved call stream, with no signal that the distinction was lost.
    */
  private def abortDuplicatePortType(using
      q: Quotes
  )(
      registryName: String,
      earlierFieldName: String,
      fieldName: String,
      fieldType: q.reflect.TypeRepr
  ): Nothing =
    import q.reflect.*
    report.errorAndAbort(
      s"""PortSubstitution derivation error in $registryName:
         |  `$earlierFieldName` and `$fieldName` both declare `${fieldType.show}`. Fakes are
         |  bound per port TYPE (`withPort[P]`), so both fields would receive the very same
         |  fake instance, and a test meaning to tell the two destinations apart could not — one
         |  call stream, interleaved.
         |
         |  A port is one external destination: give each destination its own trait, even when
         |  the shapes match (e.g. `trait PrimaryNotifier` / `trait FallbackNotifier`), and type
         |  each field with its own.
         |""".stripMargin
    )

  /** The key the fake is installed under. Taken from a summoned `ClassTag`, not from the symbol's
    * `fullName`: only the ClassTag agrees with `PortFakes`'s `withPort[P]` for a type nested in an
    * object, where the JVM name and the source name differ.
    */
  private def runtimeNameOf(using
      q: Quotes
  )(fieldType: q.reflect.TypeRepr, registryName: String, fieldName: String): Expr[String] =
    import q.reflect.*
    fieldType.asType match
      case '[t] =>
        Expr.summon[ClassTag[t]] match
          case Some(portClassTag) => '{ $portClassTag.runtimeClass.getName }
          case None =>
            report.errorAndAbort(
              s"""PortSubstitution derivation error in $registryName.$fieldName:
                 |  No ClassTag for ${fieldType.show}, so a fake could not be matched to this port.
                 |
                 |  Fix: type the field as a plain (non-generic, non-abstract) port trait, as the
                 |  external-effect skill describes.
                 |""".stripMargin
            )

  /** Every field is a port by the time this runs, so each one reads from the fake map and falls
    * back to the value the registry already held.
    */
  private def rebuildBody[Ports: Type](using
      q: Quotes
  )(
      ports: Expr[Ports],
      fakeByFieldIndex: Expr[Map[Int, Any]]
  ): Expr[Ports] =
    import q.reflect.*
    val tpe = TypeRepr.of[Ports].dealias
    val sym = tpe.typeSymbol
    val args = sym.caseFields.zipWithIndex.map { (field, index) =>
      val original = Select(ports.asTerm, field)
      tpe.memberType(field).widenTermRefByName.asType match
        case '[t] =>
          '{
            $fakeByFieldIndex
              .getOrElse(${ Expr(index) }, ${ original.asExprOf[Any] })
              .asInstanceOf[t]
          }.asTerm
    }
    Apply(Select(New(TypeTree.of[Ports]), sym.primaryConstructor), args).asExprOf[Ports]
