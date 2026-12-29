package marcel.runtime.db

import java.net.URL
import java.security.MessageDigest
import java.util.HexFormat
import scala.annotation.tailrec
import scala.util.Using

/** The app's compiled classes, read to tell whether two builds run the same code from one class.
  * The JVM and the [[BuildFingerprint.LibraryPackages]] are not the app's.
  */
private[marcel] final class AppCode(loader: ClassLoader):
  private final case class Code(digest: String, references: Set[String])

  private val read = collection.mutable.Map.empty[String, Option[Code]]

  /** Differs when `root`, or an app class that its code names directly or through others, was
    * compiled from code that does something else. Lines that only moved keep it. None when the
    * class cannot be read.
    */
  def fingerprintFrom(root: Class[?]): Option[String] =
    val rootName = root.getName.replace('.', '/')
    if isLibrary(rootName) then Some("")
    else
      Option.when(codeOf(rootName).isDefined) {
        val digest = MessageDigest.getInstance("SHA-256")
        reachable(List(rootName), Set.empty).toList.sorted
          .foreach(name =>
            digest.update(s"$name ${codeOf(name).fold("")(_.digest)}\n".getBytes("UTF-8"))
          )
        HexFormat.of.formatHex(digest.digest())
      }

  @tailrec
  private def reachable(pending: List[String], found: Set[String]): Set[String] = pending match
    case Nil => found
    case name :: rest if found.contains(name) => reachable(rest, found)
    case name :: rest =>
      reachable(codeOf(name).toList.flatMap(_.references) ++ rest, found + name)

  private def codeOf(name: String): Option[Code] =
    read.getOrElseUpdate(
      name,
      Option(loader.getResource(s"$name.class")).filterNot(isOfJvm).map(url => codeIn(url))
    )

  private def codeIn(classFile: URL): Code =
    val compiled = CompiledClass.read(Using.resource(classFile.openStream())(_.readAllBytes()))
    val digest = MessageDigest.getInstance("SHA-256")
    compiled.code.foreach(digest.update)
    Code(
      HexFormat.of.formatHex(digest.digest()),
      compiled.references.map(elementOf).filterNot(isLibrary)
    )

  private def isOfJvm(classFile: URL): Boolean = classFile.getProtocol == "jrt"

  private def isLibrary(name: String): Boolean =
    BuildFingerprint.LibraryPackages.exists(name.startsWith)

  // An array of a class is named like `[Lapp/Note;`.
  private def elementOf(name: String): String =
    if name.startsWith("[") then name.dropWhile(_ == '[').stripPrefix("L").stripSuffix(";")
    else name
