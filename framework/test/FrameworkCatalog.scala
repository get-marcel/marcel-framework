package marcel.test

import marcel.i18n.{Catalog, Locale, Message, Messages}
import munit.{Assertions, Location}

import java.nio.charset.StandardCharsets

/** The framework's own pt-BR catalog, loaded once from the classpath resource the framework ships,
  * plus the assertion every "this rejection reaches a person" test makes.
  *
  * A framework message is only correct when BOTH renderings are: the English source proves the call
  * site passes the argument names the template declares, and the pt-BR one proves the template is
  * the catalog's key rather than a sentence assembled in Scala. Loaded here once because half a
  * dozen specs need it — each of them owning its own copy of the resource plumbing is exactly the
  * duplication this file removes.
  */
object FrameworkCatalog extends Assertions:

  private val ResourcePath = "marcel-i18n/pt-BR.json"

  val ptBrCatalog: Catalog =
    val stream = Option(getClass.getClassLoader.getResourceAsStream(ResourcePath))
      .getOrElse(fail(s"missing framework catalog resource: $ResourcePath"))
    val body =
      try new String(stream.readAllBytes(), StandardCharsets.UTF_8)
      finally stream.close()
    io.circe.parser
      .parse(body)
      .flatMap(_.as[Catalog])
      .fold(failure => fail(s"framework catalog does not decode: ${failure.getMessage}"), identity)

  val ptBr: Messages = Messages.of(Locale.PtBr, ptBrCatalog)

  def assertRenders(message: Message, english: String, portuguese: String)(using
      Location
  ): Unit =
    assertEquals(Messages.source(message), english)
    assertEquals(ptBr(message), portuguese)
