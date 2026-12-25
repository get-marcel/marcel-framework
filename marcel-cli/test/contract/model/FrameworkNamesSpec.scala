package marcel.cli.contract.model

import munit.FunSuite

class FrameworkNamesSpec extends FunSuite:
  test("ImportedName places a class, a companion object, an annotation and a term") {
    assertEquals(
      ImportedName.of(classOf[marcel.core.EventDraft]).sourcePath,
      "marcel.core.EventDraft"
    )
    assertEquals(ImportedName.of(marcel.values.Email.getClass).sourcePath, "marcel.values.Email")
    assertEquals(
      ImportedName.of(classOf[marcel.entity.ownedBy]).sourcePath,
      "marcel.entity.ownedBy"
    )
    assertEquals(FrameworkNames.Term.draft.imported.sourcePath, "marcel.rules.draft")
  }

  test("declarations groups names by package and braces only several names") {
    assertEquals(
      ImportedName.declarations(
        Set(
          ImportedName.of(marcel.core.RefTo.getClass),
          ImportedName.of(classOf[marcel.core.EventDraft]),
          ImportedName.of(marcel.values.Email.getClass)
        )
      ),
      List("import marcel.core.{EventDraft, RefTo}", "import marcel.values.Email")
    )
    assertEquals(ImportedName.declarations(Set.empty), Nil)
  }

  test("qualified framework types spell their contract and source names") {
    assertEquals(QualifiedFrameworkType.HexColor.contractName, "marcel.HexColor")
    assertEquals(QualifiedFrameworkType.HexColor.sourceName, "marcel.values.HexColor")
    assertEquals(
      QualifiedFrameworkType.InclusiveDateInterval.sourceName,
      "marcel.values.DateInterval.Inclusive"
    )
    assertEquals(QualifiedFrameworkType.StoredFileRef.sourceName, "marcel.entity.StoredFileRef")
    assertEquals(QualifiedFrameworkType.FileContent.sourceName, "marcel.forms.FileContent")
  }
