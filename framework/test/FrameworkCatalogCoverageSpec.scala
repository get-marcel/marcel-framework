package marcel.test

import marcel.i18n.*
import munit.FunSuite

/** The gate on the framework's own translations: every string the framework renders must have a
  * real pt-BR entry whose placeholders match. Adding a `FrameworkCopy` definition without
  * translating it fails here.
  *
  * The comparison is `CatalogCoverage.of` — the same function `marcel i18n check` reports with over
  * an APP's manifest. The framework is just another ownership domain, so it is checked the same way
  * rather than by a hand-maintained key list.
  */
class FrameworkCatalogCoverageSpec extends FunSuite:

  private val ptBrCatalog: Catalog = FrameworkCatalog.ptBrCatalog

  private def coverage: List[CatalogCoverage] =
    CatalogCoverage.of(FrameworkCopy.definitions, ptBrCatalog, SourceTexts.empty)

  test("the framework catalog is valid"):
    assertEquals(Catalog.validate(ptBrCatalog), Nil)

  test("the framework catalog declares pt-BR"):
    assertEquals(ptBrCatalog.locale, Locale.PtBr)

  test("every framework definition has a non-pending pt-BR translation"):
    val untranslated = coverage.collect {
      case missing @ CatalogCoverage.Missing(_, _) => missing.render
      case pending @ CatalogCoverage.Pending(_, _) => pending.render
    }
    assertEquals(untranslated, Nil, s"untranslated framework strings: $untranslated")

  test("no framework translation contradicts its definition's shape or placeholders"):
    val broken = coverage.collect {
      case shape @ CatalogCoverage.ShapeMismatch(_, _, _) => shape.render
      case placeholders @ CatalogCoverage.PlaceholderMismatch(_, _, _, _) => placeholders.render
    }
    assertEquals(broken, Nil, s"broken framework translations: $broken")

  test("the catalog carries no keys the framework does not render"):
    val orphans = coverage.collect { case CatalogCoverage.Orphan(key) => key }
    assertEquals(orphans, Nil, s"orphan framework catalog keys: $orphans")

  test("no framework string is translated to itself unless it has no words to translate"):
    // Guards against a scaffolded copy-paste. `HTTP {status}` is the one string that is the same in
    // both languages.
    val copies = FrameworkCopy.definitions.messages.collect {
      case entry
          if ptBrCatalog.messages.get(entry.key).contains(CatalogEntry.Text(entry.key)) &&
            entry.key != FrameworkCopy.httpStatus.key =>
        entry.key
    }
    assertEquals(copies, Nil, s"framework strings left in English: $copies")

  test("the framework manifest registers every definition exactly once"):
    val ids = FrameworkCopy.definitions.entries.map(_.id)
    assertEquals(ids.distinct.size, ids.size)
