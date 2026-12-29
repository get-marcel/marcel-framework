package marcel.runtime.db

import java.net.URL
import scala.annotation.tailrec
import scala.util.Using

/** The app's compiled classes, read to tell whether two builds run the same code from one class.
  * The JVM and the [[BuildFingerprint.LibraryPackages]] are not the app's.
  */
private[marcel] object AppCode:
  private final case class AppClass(
      digest: Digest[Digest.Code],
      references: Set[String],
      findsByName: Boolean
  )

  /** One digest for each root whose code shows all that an instance of it does. It differs when the
    * root, or an app class that its code names directly or through others, was compiled from code
    * that does something else. Lines that only moved keep it.
    *
    * A root has none when its constructor takes values, when its class file is missing, or when
    * code it reaches can read a resource or load a class by name.
    */
  def reachedFrom(
      roots: Set[Class[?]],
      loader: ClassLoader
  ): Map[Class[?], Digest[Digest.Code]] =
    val named = roots.toList.filterNot(takesValues).map(root => root -> nameOf(root))
    val classes = readAll(named.map(_._2).filterNot(BuildFingerprint.isLibrary), loader)
    named.flatMap((root, name) => digestFrom(name, classes).map(root -> _)).toMap

  // An object inside a class or a method takes what it uses of them.
  private def takesValues(root: Class[?]): Boolean =
    root.getDeclaredConstructors.exists(_.getParameterCount > 0)

  private def nameOf(root: Class[?]): String = root.getName.replace('.', '/')

  private def digestFrom(
      root: String,
      classes: Map[String, Option[AppClass]]
  ): Option[Digest[Digest.Code]] =
    if BuildFingerprint.isLibrary(root) then Some(Digest.of())
    else
      val reached = reachable(List(root), classes, Set.empty).toList.sorted
        .map(name => name -> classes(name))
      Option.unless(classes(root).isEmpty || reached.exists(_._2.exists(_.findsByName)))(
        Digest.of(
          reached.flatMap((name, found) => List(name, found.fold("")(_.digest.text)))*
        )
      )

  @tailrec
  private def reachable(
      pending: List[String],
      classes: Map[String, Option[AppClass]],
      found: Set[String]
  ): Set[String] = pending match
    case Nil => found
    case name :: rest if found.contains(name) => reachable(rest, classes, found)
    case name :: rest =>
      reachable(classes(name).toList.flatMap(_.references) ++ rest, classes, found + name)

  // A class of the JVM, or without a class file, is found as None.
  @tailrec
  private def readAll(
      pending: List[String],
      loader: ClassLoader,
      found: Map[String, Option[AppClass]] = Map.empty
  ): Map[String, Option[AppClass]] = pending match
    case Nil => found
    case name :: rest if found.contains(name) => readAll(rest, loader, found)
    case name :: rest =>
      val read =
        Option(loader.getResource(s"$name.class")).filterNot(isOfJvm).map(file => classIn(file))
      readAll(read.toList.flatMap(_.references) ++ rest, loader, found.updated(name, read))

  private def classIn(file: URL): AppClass =
    val compiled = CompiledClass.read(Using.resource(file.openStream())(_.readAllBytes()))
    AppClass(
      Digest.fedBy(digest => compiled.code.foreach(digest.update)),
      compiled.references.map(elementOf).filterNot(BuildFingerprint.isLibrary),
      compiled.references.exists(ClassesThatFindByName) ||
        compiled.texts.exists(MethodsThatFindByName)
    )

  private val ClassesThatFindByName = Set(
    "java/io/ObjectInputStream",
    "java/lang/ClassLoader",
    "java/util/ResourceBundle",
    "java/util/ServiceLoader",
    "scala/io/Source",
    "scala/io/Source$"
  )

  // Of classes that most code uses for something else, such as Class.
  private val MethodsThatFindByName = Set(
    "findClass",
    "forName",
    "getClassLoader",
    "getContextClassLoader",
    "getResource",
    "getResourceAsStream"
  )

  private def isOfJvm(classFile: URL): Boolean = classFile.getProtocol == "jrt"

  // An array of a class is named like `[Lapp/Note;`.
  private def elementOf(name: String): String =
    if name.startsWith("[") then name.dropWhile(_ == '[').stripPrefix("L").stripSuffix(";")
    else name
