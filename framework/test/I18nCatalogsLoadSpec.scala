package marcel.test

import marcel.server.AppPublicUrl

import cats.data.NonEmptyList
import cats.effect.IO
import io.circe.syntax.*
import marcel.core.EnumName
import marcel.i18n.*
import marcel.effects.CommandPortRegistry
import munit.CatsEffectSuite
import org.http4s.Request

import java.nio.file.{Files as JFiles, Path}

/** Boot-time catalog loading: absent app catalog, broken app catalog, and the merge over the
  * framework's own `marcel-i18n/pt-BR.json` classpath resource.
  */
class I18nCatalogsLoadSpec extends CatsEffectSuite:

  private def webDirWith(catalog: Option[String]): IO[Path] =
    IO.blocking {
      val webDir = JFiles.createTempDirectory("i18n-load-spec-")
      catalog.foreach { body =>
        val i18nDir = JFiles.createDirectories(webDir.resolve("i18n"))
        JFiles.writeString(i18nDir.resolve("pt-BR.json"), body)
      }
      webDir
    }

  private def load(catalog: Option[String]): IO[Either[I18nLoadError, I18nCatalogs]] =
    webDirWith(catalog).flatMap(I18nCatalogs.load(_, Locales.frameworkDefault))

  test("a missing app catalog still yields the framework catalog"):
    load(None).map { loaded =>
      val catalogs = loaded.toOption.get
      assertEquals(catalogs.default.locale, Locale.PtBr)
      assertEquals(catalogs.default(FrameworkCopy.connecting), "Conectando...")
      assertEquals(catalogs.default(FrameworkCopy.connectionLost), "Conexão perdida.")
      assertEquals(catalogs.default(FrameworkCopy.connectionRestored), "Conexão restabelecida.")
    }

  test("the app catalog overrides the framework catalog"):
    load(Some("""{"locale":"pt-BR","messages":{"Connecting...":"Ligando..."}}""")).map { loaded =>
      assertEquals(loaded.toOption.get.default(FrameworkCopy.connecting), "Ligando...")
    }

  test("app keys the framework does not have are added"):
    load(Some("""{"locale":"pt-BR","messages":{"Book":"Agendar"}}""")).map { loaded =>
      assertEquals(
        loaded.toOption.get.default.render(TestMessages.text("Book")),
        "Agendar"
      )
    }

  test("pending enum labels do not prevent boot"):
    load(Some("""{"locale":"pt-BR","enums":{"Status":{"Draft":""}}}""")).map { loaded =>
      assert(loaded.isRight)
      assertEquals(loaded.toOption.get.default.enumLabel(EnumName("Status"), "Draft"), "Draft")
    }

  test("pending message translations do not prevent boot"):
    load(Some("""{"locale":"pt-BR","messages":{"Book":""}}""")).map { loaded =>
      assert(loaded.isRight)
      assertEquals(loaded.toOption.get.default.render(TestMessages.text("Book")), "Book")
    }

  test("malformed JSON fails, naming the file"):
    load(Some("{ not json")).map { loaded =>
      val rendered = loaded.swap.toOption.get.render
      assert(rendered.contains("pt-BR.json"), rendered)
      assert(rendered.contains("malformed"), rendered)
    }

  test("an unknown section fails, naming the file and the section"):
    load(Some("""{"locale":"pt-BR","mesages":{}}""")).map { loaded =>
      val rendered = loaded.swap.toOption.get.render
      assert(rendered.contains("pt-BR.json"), rendered)
      assert(rendered.contains("mesages"), rendered)
    }

  test("a placeholder mismatch fails, naming the file and the key"):
    load(Some("""{"locale":"pt-BR","messages":{"Hi, {name}":"Oi, {nome}"}}""")).map { loaded =>
      val rendered = loaded.swap.toOption.get.render
      assert(rendered.contains("pt-BR.json"), rendered)
      assert(rendered.contains("Hi, {name}"), rendered)
    }

  test("a catalog whose declared locale does not match its file name fails"):
    load(Some("""{"locale":"en","messages":{}}""")).map { loaded =>
      val rendered = loaded.swap.toOption.get.render
      assert(rendered.contains("'en'"), rendered)
      assert(rendered.contains("'pt-BR'"), rendered)
    }

  test("an unsupported locale has no catalog to serve"):
    load(None).map { loaded =>
      val catalogs = loaded.toOption.get
      assert(catalogs.catalogJson(Locale.PtBr).isDefined)
      // English is the source language: always renderable, with an empty catalog.
      assert(catalogs.catalogJson(Locale.En).isDefined)
      assertEquals(catalogs.messages(Locale.En)(FrameworkCopy.connecting), "Connecting...")
    }

  test("empty catalogs render the English source everywhere"):
    val catalogs = I18nCatalogs.empty(Locales.frameworkDefault)
    assertEquals(catalogs.default(FrameworkCopy.connecting), "Connecting...")

  test("sourceOnly renders the English source and keeps the declared locales"):
    val catalogs = I18nCatalogs.sourceOnly(Locales.frameworkDefault)
    assertEquals(catalogs.locales, Locales.frameworkDefault)
    assertEquals(catalogs.default(FrameworkCopy.connecting), "Connecting...")
    assertEquals(catalogs.catalog(Locale.PtBr), None)

  test("RuntimeOptions defaults to the source-only renderer"):
    val options = marcel.boot.RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      commandPorts = CommandPortRegistry(()),
      readPolicy = marcel.policy.ReadPolicy.denyAll,
      authContextEncoder = io.circe.Encoder.encodeUnit,
      dbPath = java.nio.file.Path.of("unused.db"),
      entities = Nil,
      ports = ()
    )
    assertEquals(options.i18n.locales, options.locales)
    assertEquals(options.i18n.default(FrameworkCopy.connecting), "Connecting...")

  test("catalog exposes the merged catalog, and nothing for a locale that was not loaded"):
    load(Some("""{"locale":"pt-BR","messages":{"Book":"Agendar"}}""")).map { loaded =>
      val catalogs = loaded.toOption.get
      assertEquals(
        catalogs.catalog(Locale.PtBr).flatMap(_.messages.get("Book")),
        Some(CatalogEntry.Text("Agendar"))
      )
      // Only the supported locales are loaded; English needs no catalog.
      assertEquals(catalogs.catalog(Locale.En), None)
    }

  test("an app that does not render a locale has no catalog to serve for it"):
    val enOnly = I18nCatalogs.empty(Locales.only(Locale.En))
    assertEquals(enOnly.catalogJson(Locale.PtBr), None)
    assert(enOnly.catalogJson(Locale.En).isDefined)

  test("catalogJson serves an empty catalog for a renderable locale with nothing loaded"):
    assertEquals(
      I18nCatalogs.empty(Locales.frameworkDefault).catalogJson(Locale.PtBr),
      Some(Catalog.empty(Locale.PtBr).asJson)
    )

  test("messages for a locale with no catalog renders the English source"):
    val catalogs = I18nCatalogs.empty(Locales.frameworkDefault)
    assertEquals(catalogs.messages(Locale.PtBr).locale, Locale.PtBr)
    assertEquals(catalogs.messages(Locale.PtBr)(FrameworkCopy.backToHome), "Back to home")

  test("default is the renderer for the app's declared language"):
    load(Some("""{"locale":"pt-BR","messages":{"Book":"Agendar"}}""")).map { loaded =>
      val catalogs = loaded.toOption.get
      assertEquals(catalogs.locales.default, Locale.PtBr)
      assertEquals(catalogs.default.render(TestMessages.text("Book")), "Agendar")
    }

  test("locale resolution answers with the app's default until per-user locales land"):
    // The chain is `user preference -> Accept-Language -> app default`, and only the last link is
    // wired; this pins that the wired link is the DEFAULT, not the first supported locale.
    assertEquals(LocaleResolution.resolve(Request[IO](), Locales.frameworkDefault), Locale.PtBr)
    assertEquals(
      LocaleResolution.resolve(
        Request[IO](),
        Locales.of(Locale.En, NonEmptyList.of(Locale.PtBr, Locale.En)).toOption.get
      ),
      Locale.En
    )

  test("the i18n payload round-trips through its codec"):
    val payload = I18nPayload(
      Locale.PtBr,
      Catalog(
        Locale.PtBr,
        Map("Save" -> CatalogEntry.Text("Salvar")),
        Map(EnumName("Status") -> Map("Draft" -> "Rascunho"))
      )
    )
    assertEquals(payload.asJson.as[I18nPayload], Right(payload))
    assertEquals(payload.asJson.hcursor.keys.map(_.toSet), Some(Set("locale", "catalog")))

  test("an unreadable catalog renders the file and the underlying failure"):
    val rendered = I18nLoadError.Unreadable("web/i18n/pt-BR.json", "IOException: disk gone").render
    assert(rendered.contains("web/i18n/pt-BR.json"), rendered)
    assert(rendered.contains("could not be read"), rendered)
    assert(rendered.contains("IOException: disk gone"), rendered)

  test("a malformed catalog renders the file and the parse failure"):
    val rendered = I18nLoadError.Malformed("web/i18n/pt-BR.json", "expected brace got EOF").render
    assert(rendered.contains("web/i18n/pt-BR.json"), rendered)
    assert(rendered.contains("expected brace got EOF"), rendered)

  test("a locale mismatch renders both tags"):
    assertEquals(
      I18nLoadError.LocaleMismatch("web/i18n/pt-BR.json", Locale.En, Locale.PtBr).render,
      "i18n catalog web/i18n/pt-BR.json declares locale 'en' but must declare 'pt-BR'"
    )

  test("an invalid catalog renders one line per problem"):
    val rendered = I18nLoadError
      .Invalid(
        "web/i18n/pt-BR.json",
        NonEmptyList.of(
          CatalogProblem.EmptyTranslation("Save"),
          CatalogProblem.EmptyEnumLabel(EnumName("Status"), "Draft")
        )
      )
      .render
    assertEquals(rendered.linesIterator.size, 2)
    assert(rendered.contains("'Save'"), rendered)
    assert(rendered.contains("Status.Draft"), rendered)
