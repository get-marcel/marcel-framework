package marcel.simulator

import scala.quoted.*

object PortsViewMacro:

  def selectImpl[CommandPorts: Type, Ports: Type, FrameworkPorts: Type, Fakes <: Tuple: Type](
      view: Expr[PortsView[CommandPorts, Ports, FrameworkPorts, Fakes]],
      name: Expr[String]
  )(using Quotes): Expr[Any] =
    import quotes.reflect.*

    val label = name.valueOrAbort
    val commandRegistry = TypeRepr.of[CommandPorts]
    val fullRegistry = TypeRepr.of[Ports]
    val frameworkRegistry = TypeRepr.of[FrameworkPorts]

    def declaredTypeIn(registry: TypeRepr): Option[TypeRepr] =
      registry.typeSymbol.caseFields
        .find(_.name == label)
        .map(field => registry.memberType(field))

    def fieldLabelsOf(registry: TypeRepr): List[String] =
      registry.typeSymbol.caseFields.map(_.name)

    /** The fake recorded for `declared`, newest binding first — which is what makes a scenario's
      * own `.withPort` override win over the app-level fakes value it was built from.
      */
    def fakeTypeFor[Recorded: Type](declared: TypeRepr): Option[TypeRepr] =
      Type.of[Recorded] match
        case '[headPair *: tail] =>
          TypeRepr.of[headPair].dealias match
            case AppliedType(_, List(portType, fakeType)) if portType =:= declared => Some(fakeType)
            case _ => fakeTypeFor[tail](declared)
        case _ => None

    def read(registry: TypeRepr, registryValue: Expr[Any], declared: TypeRepr): Expr[Any] =
      registry.asType match
        case '[registryType] =>
          val typedRegistry = '{ $registryValue.asInstanceOf[registryType] }.asTerm
          val field = Select.unique(typedRegistry, label).asExpr
          fakeTypeFor[Fakes](declared).getOrElse(declared).asType match
            case '[observed] => '{ $field.asInstanceOf[observed] }

    val inFullRegistry = declaredTypeIn(fullRegistry)
    val inCommandRegistry = declaredTypeIn(commandRegistry)
    val inFrameworkRegistry = declaredTypeIn(frameworkRegistry)
    val frameworkClash =
      for
        fromApp <- inFullRegistry.orElse(inCommandRegistry)
        fromFramework <- inFrameworkRegistry
        if !(fromApp =:= fromFramework)
      yield (fromApp, fromFramework)

    frameworkClash.foreach((fromApp, fromFramework) =>
      report.errorAndAbort(
        s"'$label' is an app port of type ${fromApp.show} and a framework port of type " +
          s"${fromFramework.show} in ${frameworkRegistry.show}.\nOne name is one port: rename " +
          "the app's field, or declare it as the framework's trait."
      )
    )

    (inFullRegistry, inCommandRegistry, inFrameworkRegistry) match
      case (None, None, None) =>
        val known = (fieldLabelsOf(fullRegistry) ++ fieldLabelsOf(commandRegistry) ++
          fieldLabelsOf(frameworkRegistry)).distinct.sorted
        report.errorAndAbort(
          s"'$label' is not a port of this app.\n" +
            s"Ports declared in ${fullRegistry.show} / ${commandRegistry.show} / " +
            s"${frameworkRegistry.show}: " +
            (if known.isEmpty then "(none)" else known.mkString(", "))
        )
      case (Some(fromFull), Some(fromCommand), _) if !(fromFull =:= fromCommand) =>
        report.errorAndAbort(
          s"'$label' is declared in both port registries under different types " +
            s"(${fromFull.show} in ${fullRegistry.show}, ${fromCommand.show} in " +
            s"${commandRegistry.show}).\nOne name is one port: give the two fields different " +
            "names, or declare the same trait in both."
        )
      case (Some(declared), _, _) => read(fullRegistry, '{ $view.portRegistries.ports }, declared)
      case (None, Some(declared), _) =>
        read(commandRegistry, '{ $view.portRegistries.commandPorts }, declared)
      case (None, None, Some(declared)) =>
        read(frameworkRegistry, '{ $view.portRegistries.frameworkPorts }, declared)
