package marcel.cli.inspection.tasty

import marcel.cli.contract.model.*
import scala.collection.mutable
import scala.quoted.Quotes
import scala.tasty.inspector.{Inspector, Tasty, TastyInspector}

import java.io.File
import marcel.policy.PermissionScope
import marcel.cli.scaffold.FrameworkJars
import munit.FunSuite

/** Checks FrameworkTypes against framework and stdlib symbols. */
class FrameworkTypesConformanceSuite extends FunSuite:

  private final class SymbolCollector extends Inspector:
    val fullNames: mutable.Set[String] = mutable.Set.empty

    /** Parameter order determines the `verbs` default getter name. */
    var writeConstraintOnParams: List[String] = Nil

    /** Literal defaults read through the extractor's symbol anchors. */
    val writeConstraintVerbDefaults: mutable.Map[String, List[ContractMutationVerb]] =
      mutable.Map.empty

    /** Public temporal chain members checked against extractor allowlists. */
    val temporalHopMembers: mutable.Map[String, mutable.Set[String]] = mutable.Map.empty

    /** Term parameter names of each overload of a method read by name. */
    val parameterNames: mutable.Map[String, List[Set[String]]] = mutable.Map.empty

    def inspect(using quotes: Quotes)(tastys: List[Tasty[quotes.type]]): Unit =
      import quotes.reflect.*

      def peel(term: Term): Term =
        term match
          case Inlined(_, _, expansion) => peel(expansion)
          case Typed(expression, _) => peel(expression)
          case Block(Nil, expression) => peel(expression)
          case other => other

      def argumentLists(term: Term): List[List[Term]] =
        term match
          case Apply(function, values) => argumentLists(function) :+ values
          case TypeApply(function, _) => argumentLists(function)
          case _ => Nil

      def symbolOf(term: Term): String =
        if term.symbol == Symbol.noSymbol then "" else term.symbol.fullName

      /** Unreadable defaults fail instead of passing with no observed verbs. */
      def literalVerbs(term: Term): Option[List[ContractMutationVerb]] =
        val call = peel(term)
        Option
          .when(FrameworkTypes.SetApplyForms(symbolOf(call)))(call)
          .flatMap(argumentLists(_).flatten.headOption.map(peel))
          .collect { case Repeated(elements, _) => elements }
          .flatMap { elements =>
            val verbs = elements
              .flatMap(element => FrameworkTypes.MutationVerbForms.get(symbolOf(peel(element))))
            Option.when(verbs.sizeIs == elements.size)(verbs)
          }

      /** Excludes constructors, generated methods, and inaccessible members. */
      def isAuthorWritable(symbol: Symbol): Boolean =
        symbol.name != "<init>" &&
          !symbol.flags.is(Flags.Synthetic) && !symbol.flags.is(Flags.Artifact) &&
          !symbol.flags.is(Flags.Private) && !symbol.flags.is(Flags.Protected) &&
          symbol.privateWithin.isEmpty

      tastys.foreach { tasty =>
        object traverser extends TreeTraverser:
          override def traverseTree(tree: Tree)(owner: Symbol): Unit =
            tree match
              case definition: Definition if definition.symbol != Symbol.noSymbol =>
                fullNames += definition.symbol.fullName
                definition match
                  case method: DefDef
                      if FrameworkTypes.ParametersReadByName.exists(
                        _.method == FrameworkMethod(method.symbol.fullName)
                      ) =>
                    val name = FrameworkMethod(method.symbol.fullName).fullName
                    val declared = method.termParamss.flatMap(_.params.map(_.name)).toSet
                    parameterNames.update(name, declared :: parameterNames.getOrElse(name, Nil))
                  case _ => ()
                definition match
                  case method: DefDef
                      if method.symbol.owner.fullName.stripSuffix("$") ==
                        FrameworkMarker.WriteConstraint.fullName =>
                    if method.name == "on" then
                      writeConstraintOnParams = method.termParamss.flatMap(_.params.map(_.name))
                    else if method.name.startsWith("on$default$") then
                      method.rhs
                        .flatMap(literalVerbs)
                        .foreach(writeConstraintVerbDefaults.update(method.name, _))
                  case method: DefDef
                      if FrameworkTypes.TemporalHopCoverage.contains(
                        method.symbol.owner.fullName.stripSuffix("$")
                      ) && isAuthorWritable(method.symbol) =>
                    val hopOwner = method.symbol.owner.fullName.stripSuffix("$")
                    temporalHopMembers.getOrElseUpdate(hopOwner, mutable.Set.empty) += method.name
                  case _ => ()
              case _ => ()
            super.traverseTree(tree)(owner)
        traverser.traverseTree(tasty.ast)(Symbol.spliceOwner)
      }

  /** Normalize module-owner separators in symbol names. */
  private def normalize(fqn: String): String = fqn.replace("$", "")

  private val parametersReadByMethod: Map[String, Set[String]] =
    FrameworkTypes.ParametersReadByName
      .groupMap(_.method.fullName)(_.name)
      .view
      .mapValues(_.toSet)
      .toMap

  test("every FrameworkTypes name matches a real framework Symbol.fullName") {
    val frameworkJar = FrameworkJars.jvmJar.toString

    val depClasspath = sys.env
      .get("MARCEL_FRAMEWORK_CLASSPATH")
      .map(_.trim)
      .filter(_.nonEmpty)
      .getOrElse(
        fail(
          "MARCEL_FRAMEWORK_CLASSPATH unset — run via ./test.sh (it exports the framework's " +
            "full dependency classpath so the TASTy inspector can resolve framework symbols)"
        )
      )
      .split(File.pathSeparator)
      .toList
      .filter(_.nonEmpty)

    val collector = SymbolCollector()
    val ok = TastyInspector.inspectAllTastyFiles(Nil, List(frameworkJar), depClasspath)(collector)
    assert(
      ok,
      "TASTy inspection of the framework jar failed (incomplete MARCEL_FRAMEWORK_CLASSPATH?)"
    )

    val names = collector.fullNames.toSet
    val normalized = names.map(normalize)

    // Markers must stay top-level or their derived names change.
    FrameworkTypes.allTypeFqns.foreach { fqn =>
      assert(!fqn.contains('$'), s"$fqn contains '$$' — marker moved into an object?")
      assert(
        names.contains(fqn),
        s"$fqn is not a Symbol.fullName in the framework jar (renamed/moved?). " +
          s"Nearest: ${names.filter(_.endsWith(fqn.split('.').last)).take(5)}"
      )
    }

    assert(
      FrameworkTypes.TemporalRuleSetPrefix == FrameworkMarker.TemporalRuleSet.fullName + "[",
      FrameworkTypes.TemporalRuleSetPrefix
    )

    // Normalize object members before checking read-policy anchors.
    (FrameworkTypes.ReadRuleEntryOfForms ++ FrameworkTypes.ReadVisibilityForms.keySet)
      .map(normalize)
      .foreach { name =>
        assert(
          normalized.contains(name),
          s"$name is not a framework symbol (read-policy preset renamed/moved?)"
        )
      }

    // Normalize object members before checking access-rule anchors.
    (FrameworkTypes.AccessBuilderForms.keySet ++ FrameworkTypes.AccessRuleOrForms ++
      FrameworkTypes.FrameworkScopeForms.keySet)
      .map(normalize)
      .foreach { name =>
        assert(
          normalized.contains(name),
          s"$name is not a framework symbol (AccessRule builder renamed/moved?)"
        )
      }

    // transition uses workflow.scala's synthetic module owner.
    (FrameworkTypes.TransitionsApplyForms ++ FrameworkTypes.TransitionsNoGuardForms ++
      FrameworkTypes.TransitionForms)
      .map(normalize)
      .foreach { name =>
        assert(
          normalized.contains(name),
          s"$name is not a framework symbol (lifecycle DSL renamed/moved, or workflow.scala " +
            "renamed?). Nearest: " +
            names.filter(_.endsWith(name.split('.').last)).take(5)
        )
      }

    // Route and table builders must retain their extracted symbol names.
    (FrameworkTypes.RoutesTableForms ++ FrameworkTypes.RouteStaticForms ++
      FrameworkTypes.RouteApplyForms ++ FrameworkTypes.RoutesTableEntryForms ++
      FrameworkTypes.PublicPagesForms ++ FrameworkTypes.DescribedPageForms ++
      FrameworkTypes.UndescribedPageForms ++ FrameworkTypes.StaticPageForms ++
      FrameworkTypes.StaticUrlForms +
      s"${FrameworkMarker.MarcelApp.fullName}.${FrameworkTypes.PublicPagesMember}")
      .map(normalize)
      .foreach { name =>
        assert(
          normalized.contains(name),
          s"$name is not a framework symbol (Route builder renamed/moved?)"
        )
      }

    // Normalize module names when checking TemporalRules.empty.
    val emptyPresent = FrameworkTypes.TemporalRulesEmptyForms
      .map(normalize)
      .exists(normalized.contains)
    assert(
      emptyPresent,
      s"none of ${FrameworkTypes.TemporalRulesEmptyForms} matches a framework symbol " +
        "(TemporalRules.empty renamed/removed?)"
    )

    // Normalize temporal DSL member names before checking extractor anchors.
    (FrameworkTypes.TemporalRulesOfForms ++ FrameworkTypes.TemporalRuleAtForms ++
      FrameworkTypes.AtBuilderApplyForms ++ FrameworkTypes.TemporalBuilderForms.keySet ++
      FrameworkTypes.TemporalStepForms.keySet)
      .map(normalize)
      .foreach { name =>
        assert(
          normalized.contains(name),
          s"$name is not a framework symbol (temporal DSL renamed/moved?)"
        )
      }

    // Also detect new public hops missing from the extractor allowlist.
    FrameworkTypes.TemporalHopCoverage.foreach { case (hopOwner, allowlisted) =>
      val declared = collector.temporalHopMembers.get(hopOwner).map(_.toSet).getOrElse(Set.empty)
      assert(
        declared.nonEmpty,
        s"no public members read for $hopOwner (renamed/moved, or the TASTy shape changed?)"
      )
      assertEquals(
        declared,
        allowlisted,
        s"$hopOwner's public members and the contract allowlist disagree. Missing from the " +
          s"allowlist (correct app code the extractor would REJECT): ${declared -- allowlisted}. " +
          s"Allowlisted but gone from the framework: ${allowlisted -- declared}."
      )
    }

    // Normalize write-constraint members before checking their anchors.
    (FrameworkTypes.WriteConstraintSetApplyForms ++ FrameworkTypes.WriteConstraintSetEmptyForms ++
      FrameworkTypes.WriteConstraintOnForms ++ FrameworkTypes.MutationVerbForms.keySet)
      .map(normalize)
      .foreach { name =>
        assert(
          normalized.contains(name),
          s"$name is not a framework symbol (write-constraint DSL renamed/moved?)"
        )
      }

    FrameworkTypes.SpecNameApplyForms.map(normalize).foreach { name =>
      assert(normalized.contains(name), s"$name is not a framework symbol (spec name renamed?)")
    }

    // Normalize domain-write members, including file-owned extensions.
    FrameworkTypes.DomainWriteForms.map(normalize).foreach { name =>
      assert(
        normalized.contains(name),
        s"$name is not a framework symbol (domain-write entry point renamed/moved?)"
      )
    }

    // A term has no class, so only TASTy shows it still sits in its package.
    FrameworkNames.Term.values.map(_.imported).foreach { term =>
      val fileOwned = s"${term.packageName}\\.[^.]+\\$$package\\$$?\\.${term.name}".r
      assert(
        names.exists(fileOwned.matches),
        s"${term.sourcePath} is not a top-level framework term (moved or renamed?)"
      )
    }

    FrameworkTypes.AccessDeclarationMembers.map(_.fullName).foreach { name =>
      assert(normalized.contains(name), s"$name is not a framework symbol (app access renamed?)")
    }

    parametersReadByMethod.foreach { (method, expected) =>
      val overloads = collector.parameterNames.getOrElse(method, Nil)
      assert(
        overloads.exists(declared => expected.subsetOf(declared)),
        s"no overload of $method declares every parameter in ${expected.toList.sorted} " +
          s"(renamed?). Found: $overloads"
      )
    }

    FrameworkTypes.FullyReadAccessMethods.map(_.fullName).foreach { method =>
      val overloads = collector.parameterNames.getOrElse(method, Nil)
      assert(
        overloads.contains(parametersReadByMethod(method)),
        s"$method declares parameters the access reader ignores. Found: $overloads"
      )
    }

    // An overload without access and guard reads as declaring neither.
    val transitionPolicies =
      Set(FrameworkTypes.TransitionAccess.name, FrameworkTypes.TransitionGuard.name)
    val shortTransition = Set(
      FrameworkTypes.TransitionName.name,
      FrameworkTypes.TransitionFrom.name,
      FrameworkTypes.TransitionTo.name
    )
    collector.parameterNames
      .getOrElse(FrameworkTypes.TransitionAccess.method.fullName, Nil)
      .foreach { declared =>
        assert(
          declared == shortTransition || transitionPolicies.subsetOf(declared),
          s"a transition overload declares $declared: neither the short form nor access and guard"
        )
      }

    // Read the declared default by parameter position and extractor anchors.
    val verbsIndex = collector.writeConstraintOnParams.indexOf("verbs")
    assert(
      verbsIndex >= 0,
      s"WriteConstraint.on has no 'verbs' parameter (found ${collector.writeConstraintOnParams})"
    )
    // Concatenate because `$` is special in interpolated strings.
    val verbsDefaultGetter = "on$default$" + (verbsIndex + 1)
    assertEquals(
      collector.writeConstraintVerbDefaults.get(verbsDefaultGetter),
      Some(FrameworkTypes.DefaultMutationVerbs),
      "FrameworkTypes.DefaultMutationVerbs no longer matches the framework's declared `verbs` " +
        s"default (read ${collector.writeConstraintVerbDefaults})"
    )
  }

  /** Reflection guards stdlib Set owners absent from framework TASTy. */
  test("set anchors match real scala.collection members") {
    // Check declaring owners; inherited methods resolve to different symbols.
    val companion = scala.collection.immutable.Set.getClass
    assert(
      FrameworkTypes.SetEmptyForms.contains(s"${companion.getName}.empty"),
      s"${FrameworkTypes.SetEmptyForms} does not cover ${companion.getName}.empty"
    )
    assert(
      companion.getDeclaredMethods.exists(_.getName == "empty"),
      s"empty is not declared by ${companion.getName} (Set.empty moved to a supertype?)"
    )

    val factory = classOf[scala.collection.IterableFactory[List]]
    assert(
      factory.isAssignableFrom(companion),
      s"${companion.getName} is no longer a ${factory.getName}"
    )
    assert(
      FrameworkTypes.SetApplyForms.contains(s"${factory.getName}.apply"),
      s"${FrameworkTypes.SetApplyForms} does not cover ${factory.getName}.apply"
    )
    assert(
      factory.getDeclaredMethods.exists(_.getName == "apply"),
      s"apply is not declared by ${factory.getName} (Set(...) resolves elsewhere now?)"
    )
    assert(
      FrameworkTypes.ImmutableSet == classOf[scala.collection.immutable.Set[?]].getName,
      FrameworkTypes.ImmutableSet
    )
  }

  /** Reflection guards stdlib duration owners absent from framework TASTy. */
  test("duration anchors match real scala.concurrent.duration members") {
    // Check declared duration members because inherited symbols differ.
    val conversions = Class.forName(FrameworkTypes.DurationConversions)
    val members = conversions.getDeclaredMethods.map(_.getName).toSet
    List(
      "millisecond",
      "milliseconds",
      "millis",
      "second",
      "seconds",
      "minute",
      "minutes",
      "hour",
      "hours",
      "day",
      "days"
    ).foreach { unit =>
      assert(
        members.contains(unit),
        s"$unit is not declared by ${FrameworkTypes.DurationConversions} (stdlib duration DSL " +
          "moved to a supertype or renamed?)"
      )
    }

    val companion = scala.concurrent.duration.Duration.getClass
    assert(
      FrameworkTypes.DurationApplyForms.contains(s"${companion.getName}.apply"),
      s"${FrameworkTypes.DurationApplyForms} does not cover ${companion.getName}.apply"
    )
    assert(
      companion.getDeclaredMethods.exists(method =>
        method.getName == "apply" &&
          method.getParameterTypes.toList == List(classOf[Long], classOf[String])
      ),
      "Duration.apply(Long, String) is gone (legacy generated duration form unreadable)"
    )
  }

  /** Reflect stdlib pair symbols used by escalation steps. */
  test("literal-pair anchors match real scala stdlib members") {
    // Decode bytecode names before checking the declared arrow method.
    val arrow = classOf[scala.Predef.ArrowAssoc[?]]
    val arrowMembers = arrow.getDeclaredMethods
      .map(method => scala.reflect.NameTransformer.decode(method.getName))
      .toSet
    assert(
      arrowMembers.contains("->"),
      s"${arrow.getName} no longer declares '->' (pair literals unreadable): $arrowMembers"
    )
    assert(
      FrameworkTypes.ArrowAssocForms.contains(
        s"${scala.Predef.getClass.getName}.ArrowAssoc.->"
      ),
      s"${FrameworkTypes.ArrowAssocForms} does not cover ${scala.Predef.getClass.getName}"
    )

    val tuple = Tuple2.getClass
    assert(
      FrameworkTypes.Tuple2ApplyForms.contains(s"${tuple.getName}.apply"),
      s"${FrameworkTypes.Tuple2ApplyForms} does not cover ${tuple.getName}.apply"
    )
    assert(
      tuple.getDeclaredMethods.exists(_.getName == "apply"),
      s"${tuple.getName} no longer declares 'apply' (tuple literals unreadable)"
    )
  }

  /** Directly checks the symbol maps used to classify temporal builder hops. */
  test("temporal hop enums derive the symbol forms the extractor matches on") {
    assertEquals(
      FrameworkTypes.TemporalBuilderForms.get(
        s"${FrameworkMarker.TemporalRuleBuilder.fullName}.withSystemWriteScope"
      ),
      Some(TemporalBuilderHop.WithSystemWriteScope)
    )
    // Terminal methods belong to the stage returned by ifAlreadyPast.
    assertEquals(
      FrameworkTypes.TemporalBuilderForms
        .get(s"${FrameworkMarker.TemporalRuleBuilder.fullName}.ifAlreadyPast"),
      Some(TemporalBuilderHop.IfAlreadyPast)
    )
    assertEquals(
      FrameworkTypes.TemporalBuilderForms.get(
        s"${FrameworkMarker.TemporalRuleTerminal.fullName}.emit"
      ),
      Some(TemporalBuilderHop.Emit)
    )
    assertEquals(
      FrameworkTypes.TemporalBuilderForms.get(
        s"${FrameworkMarker.TemporalRuleBuilder.fullName}.emit"
      ),
      None
    )
    assertEquals(
      TemporalBuilderHop.values
        .map(hop =>
          val owner =
            if hop.isTerminal then FrameworkMarker.TemporalRuleTerminal.fullName
            else FrameworkMarker.TemporalRuleBuilder.fullName
          FrameworkTypes.TemporalBuilderForms.get(s"$owner.${hop.member}")
        )
        .toList,
      TemporalBuilderHop.values.map(Some(_)).toList
    )
    // Duplicate member names would collapse hop entries in the map.
    assertEquals(FrameworkTypes.TemporalBuilderForms.size, TemporalBuilderHop.values.length)
    assertEquals(
      FrameworkTypes.TemporalBuilderForms.get("marcel.rules.TemporalRuleBuilder.copy"),
      None
    )

    // Step members use both module-name spellings.
    assertEquals(
      FrameworkTypes.TemporalStepForms.get("marcel.rules.Step$.atDeadline"),
      Some(TemporalStepKind.AtDeadline)
    )
    assertEquals(
      FrameworkTypes.TemporalStepForms.get("marcel.rules.Step.atDeadline"),
      Some(TemporalStepKind.AtDeadline)
    )
    assertEquals(
      FrameworkTypes.TemporalStepForms.values.toSet,
      TemporalStepKind.values.toSet
    )
    assertEquals(FrameworkTypes.TemporalStepForms.get("marcel.rules.Step$.apply"), None)

    // Resolve both enum-companion spellings for each case.
    assertEquals(
      FrameworkTypes.AlreadyPastForms.get("marcel.rules.AlreadyPast$.Skip"),
      Some(AlreadyPast.Skip)
    )
    assertEquals(
      FrameworkTypes.AlreadyPastForms.get("marcel.rules.AlreadyPast.Skip"),
      Some(AlreadyPast.Skip)
    )
    assertEquals(
      FrameworkTypes.AlreadyPastForms.get("marcel.rules.AlreadyPast.FireNow"),
      Some(AlreadyPast.FireNow)
    )
    assertEquals(FrameworkTypes.AlreadyPastForms.values.toSet, AlreadyPast.values.toSet)
    assertEquals(FrameworkTypes.AlreadyPastForms.get("marcel.rules.AlreadyPast.values"), None)
  }

  test("FrameworkScopeForms reads every framework scope and no other value") {
    assertEquals(
      FrameworkTypes.FrameworkScopeForms.values.toSet,
      PermissionScope.frameworkScopes.map(_.value)
    )
  }

  test("every contract mutation verb reads from its framework verb in both spellings") {
    ContractMutationVerb.values.foreach { verb =>
      assertEquals(
        FrameworkTypes.MutationVerbForms.get(s"marcel.rules.MutationVerb$$.$verb"),
        Some(verb)
      )
      assertEquals(
        FrameworkTypes.MutationVerbForms.get(s"marcel.rules.MutationVerb.$verb"),
        Some(verb)
      )
    }
    assertEquals(FrameworkTypes.MutationVerbForms.size, 2 * ContractMutationVerb.values.length)
  }

  test("every access builder reads from its AccessRule member in both spellings") {
    AccessBuilder.values.foreach { builder =>
      assertEquals(
        FrameworkTypes.AccessBuilderForms.get(s"marcel.policy.AccessRule$$.${builder.member}"),
        Some(builder)
      )
      assertEquals(
        FrameworkTypes.AccessBuilderForms.get(s"marcel.policy.AccessRule.${builder.member}"),
        Some(builder)
      )
    }
    assertEquals(FrameworkTypes.AccessBuilderForms.size, 2 * AccessBuilder.values.length)
  }

  test("TemporalBuilderHop.isTerminal identifies only emit and escalate") {
    assertEquals(
      TemporalBuilderHop.values.filter(_.isTerminal).toList,
      List(TemporalBuilderHop.Emit, TemporalBuilderHop.Escalate)
    )
    assert(TemporalBuilderHop.values.filterNot(_.isTerminal).nonEmpty)
  }

  test("temporal hop coverage names every chain owner and its whole member set") {
    assertEquals(
      FrameworkTypes.TemporalHopCoverage,
      Map(
        "marcel.rules.AtBuilder" -> Set("apply"),
        "marcel.rules.TemporalRuleBuilder" ->
          Set("minus", "plus", "onlyWhile", "withSystemWriteScope", "ifAlreadyPast"),
        "marcel.rules.TemporalRuleTerminal" -> Set("emit", "escalate"),
        "marcel.rules.Step" -> Set("before", "atDeadline", "after")
      )
    )
    // Cover chain owners; TemporalRules reconcile APIs are not chain hops.
    assertEquals(
      FrameworkTypes.TemporalHopCoverage.keySet,
      Set(
        FrameworkMarker.AtBuilder.fullName,
        FrameworkMarker.TemporalRuleBuilder.fullName,
        FrameworkMarker.TemporalRuleTerminal.fullName,
        "marcel.rules.Step"
      )
    )
  }
