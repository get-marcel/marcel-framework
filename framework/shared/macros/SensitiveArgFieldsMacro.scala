package marcel.macros

import marcel.codec.{ArgsSignature, SensitiveArgFields}
import marcel.core.CommandSpec
import marcel.entity.{Patch, StoredFileRef}
import marcel.schema.SchemaFingerprint
import marcel.values.SensitiveValue

import scala.quoted.*

/** Macro implementation for `SensitiveArgFields.derived`. Reads the case-class fields of the args
  * type `A` and collects the names whose STATIC field type has `SensitiveValue` evidence in scope
  * (`Expr.summon[SensitiveValue[ft]]`). The redaction scan reads only top-level fields: redaction
  * replaces a whole top-level value. Sensitive effect parameters are independently protected by the
  * effect-rewire macro. The same derivation refuses an args type that carries a `StoredFileRef`.
  *
  * Lives in its own compilation unit because a Scala 3 macro must be defined separately from where
  * it is spliced (`SensitiveArgFields.derived`).
  */
object SensitiveArgFieldsMacro:

  def derive[A: Type](using q: Quotes): Expr[SensitiveArgFields[A]] =
    import q.reflect.*

    val tpe = TypeRepr.of[A].dealias
    val sym = tpe.typeSymbol

    val fields: List[Symbol] =
      if sym.flags.is(Flags.Case) && sym.caseFields.nonEmpty then sym.caseFields else Nil

    pathTo(tpe, List(sym.name))(_ =:= TypeRepr.of[StoredFileRef]).foreach { path =>
      report.errorAndAbort(
        s"command argument ${path.mkString(".")} carries a StoredFileRef. A caller could send " +
          "any key, so a command never receives one: take the file as FileContent and declare " +
          "its upload with StoredFileRef.upload(content)."
      )
    }

    checkPatches(tpe)

    val names: List[String] =
      fields.flatMap { f =>
        tpe.memberType(f).asType match
          case '[ft] =>
            Expr.summon[SensitiveValue[ft]] match
              case Some(_) => Some(f.name)
              case None => None
      }
    // The full declared field-name set — the fail-closed guard input against renaming codecs
    // (see `SensitiveArgFields.declared`).
    val declared: List[String] = fields.map(_.name)

    val nameExprs = Expr.ofList(names.map(Expr(_)))
    val declaredExprs = Expr.ofList(declared.map(Expr(_)))
    val fingerprint = Expr(SchemaFingerprint.ofCommandArgs[A])
    val signature: Expr[Option[ArgsSignature]] = '{ $fingerprint.map(ArgsSignature(_)) }
    '{ new SensitiveArgFields[A]($nameExprs.toSet, $declaredExprs.toSet, $signature) }

  private def checkPatches(using q: Quotes)(args: q.reflect.TypeRepr): Unit =
    import q.reflect.*
    val commandSpec = TypeRepr.of[CommandSpec].typeSymbol
    val spec = Iterator
      .iterate(Symbol.spliceOwner)(_.owner)
      .takeWhile(!_.isNoSymbol)
      .find(_.isClassDef)
      .filter(_.typeRef.baseClasses.contains(commandSpec))
    val argsPath = List(args.typeSymbol.name)
    def isPatch(tpe: TypeRepr): Boolean = tpe.typeSymbol == TypeRepr.of[Patch].typeSymbol
    def hidesPatch(tpe: TypeRepr): Boolean =
      !isPatch(tpe) && !isWalkedAtRuntime(tpe) && pathTo(tpe, Nil)(isPatch).isDefined
    for
      owner <- spec
      path <- pathTo(args, argsPath)(hidesPatch, isEntered = !isPatch(_))
    do
      report.errorAndAbort(
        s"${owner.name.stripSuffix("$")} holds a Patch in ${path.mkString(".")}, inside a type " +
          "the framework cannot look into, so `whenDataChangedSinceSeen` would never " +
          "see it. Hold the Patch in a case class or a standard collection such as List."
      )
    for
      owner <- spec
      if !(owner.declaredMethods ++ owner.declaredFields).exists(
        _.name == "whenDataChangedSinceSeen"
      )
      path <- pathTo(args, argsPath)(isPatch)
    do
      report.errorAndAbort(
        s"${owner.name.stripSuffix("$")} edits through a Patch (${path.mkString(".")}), so it " +
          "declares what happens when a field it changes was changed by someone else since the " +
          "person saw it. Add `override def whenDataChangedSinceSeen(conflict: " +
          s"Conflict[${args.typeSymbol.name}]) = Reject(Copy.x)` to store nothing and show that " +
          "message, or answer `Overwrite` to store the edit over the newer value."
      )

  // Keep in step with `PatchConflicts.patchesIn`.
  private def isWalkedAtRuntime(using q: Quotes)(tpe: q.reflect.TypeRepr): Boolean =
    import q.reflect.*
    val sym = tpe.typeSymbol
    val isTransparent = tpe match
      case OrType(_, _) => true
      case _ => representation(tpe).isDefined
    isTransparent ||
    List(TypeRepr.of[Product], TypeRepr.of[Iterable[Any]]).exists(walked =>
      tpe.baseClasses.contains(walked.typeSymbol)
    ) ||
    (sym.flags.is(Flags.Sealed) && (sym.flags.is(Flags.Abstract) || sym.flags.is(Flags.Trait)) &&
      sym.children.filter(_.isClassDef).forall(child => isWalkedAtRuntime(child.typeRef)))

  private def representation(using
      q: Quotes
  )(
      tpe: q.reflect.TypeRepr
  ): Option[q.reflect.TypeRepr] =
    import q.reflect.*
    tpe match
      case alias: TypeRef if alias.isOpaqueAlias => Some(alias.translucentSuperType)
      case AppliedType(alias: TypeRef, args) if alias.isOpaqueAlias =>
        Some(alias.translucentSuperType.appliedTo(args))
      case _ => None

  private[macros] def sensitivePath(using
      q: Quotes
  )(root: q.reflect.TypeRepr, rootPath: List[String]): Option[List[String]] =
    pathTo(root, rootPath)(_.asType match
      case '[part] => Expr.summon[SensitiveValue[part]].isDefined)

  private def pathTo(using
      q: Quotes
  )(root: q.reflect.TypeRepr, rootPath: List[String])(
      matches: q.reflect.TypeRepr => Boolean,
      isEntered: q.reflect.TypeRepr => Boolean = (_: q.reflect.TypeRepr) => true
  ): Option[List[String]] =
    import q.reflect.*
    type Found = (Option[List[String]], Set[String])
    def parts(tpe: TypeRepr, path: List[String]): List[(TypeRepr, List[String])] =
      val sym = tpe.typeSymbol
      def fields(owned: List[Symbol]) =
        owned.map(field => tpe.memberType(field) -> (path :+ field.name))
      val alternatives =
        if sym.flags.is(Flags.Sealed) || sym.flags.is(Flags.Enum) then
          sym.children.filter(_.isClassDef).map(child => child.typeRef -> (path :+ child.name))
        else Nil
      (tpe, representation(tpe)) match
        case (OrType(left, right), _) => List(left -> path, right -> path)
        case (_, Some(underlying)) => List(underlying -> path)
        case _ if sym.flags.is(Flags.Case) => fields(sym.caseFields) ++ alternatives
        case _ =>
          val accessors = sym.declaredFields.filter(_.flags.is(Flags.ParamAccessor))
          tpe.typeArgs.map(_ -> path) ++ fields(accessors) ++ alternatives
    def loop(candidate: TypeRepr, path: List[String], seen: Set[String]): Found =
      val tpe = candidate.dealias
      if matches(tpe) then (Some(path), seen)
      else if seen(tpe.show) || !isEntered(tpe) then (None, seen)
      else
        parts(tpe, path).foldLeft[Found]((None, seen + tpe.show)) {
          case (found @ (Some(_), _), _) => found
          case ((None, visited), (part, at)) => loop(part, at, visited)
        }
    loop(root, rootPath, Set.empty)._1
