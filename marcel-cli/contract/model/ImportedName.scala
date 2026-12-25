package marcel.cli.contract.model

/** The Scala import name of a top-level declaration. */
private[cli] final case class ImportedName private (packageName: String, name: String):
  def sourcePath: String = s"$packageName.$name"

private[cli] object ImportedName:
  /** The import name of the declaration `runtimeClass` represents, including the companion of a
    * top-level opaque type.
    */
  def of(runtimeClass: Class[?]): ImportedName =
    val packageName = runtimeClass.getPackageName
    // A top-level opaque type's companion compiles inside `<file>$package$`.
    val declared = runtimeClass.getName.stripPrefix(s"$packageName.").split("\\$package\\$").last
    ImportedName(packageName, declared.stripSuffix("$"))

  /** A top-level term named `name` in the package of `neighbor`. */
  def termBeside(neighbor: Class[?], name: String): ImportedName =
    ImportedName(neighbor.getPackageName, name)

  /** A declaration on the app's classpath but not the CLI's, such as munit's `FunSuite`. */
  def outsideCli(packageName: String, name: String): ImportedName =
    ImportedName(packageName, name)

  /** One import per package, sorted; braces only around several names. */
  def declarations(names: Set[ImportedName]): List[String] =
    names.groupBy(_.packageName).toList.sortBy(_._1).map { (packageName, imported) =>
      imported.map(_.name).toList.sorted match
        case List(single) => s"import $packageName.$single"
        case several => s"import $packageName.{${several.mkString(", ")}}"
    }
