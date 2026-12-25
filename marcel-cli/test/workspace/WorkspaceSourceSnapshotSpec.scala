package marcel.cli.workspace

import munit.FunSuite

import java.nio.file.Files

final class WorkspaceSourceSnapshotSpec extends FunSuite:

  test("a snapshot reads every Scala source under the source roots, in root order") {
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-workspace-snapshot"))
    workspace.write("test-js/PageSpec.scala", "// marcel-contract-test: home\n")
    workspace.write("shared/Entities.scala", "package app\n")
    workspace.write("jvm/nested/Handlers.scala", "x\n// marcel-pending: LeadHandler\n")
    workspace.write("shared/notes.txt", "// marcel-pending: Ignored\n")
    workspace.write("web/App.scala", "// marcel-pending: OutsideRoots\n")
    val snapshot = WorkspaceSourceSnapshot.read(workspace)
    assertEquals(
      snapshot.files.map(file => file.root -> file.path),
      List(
        SourceRoot.Shared -> "shared/Entities.scala",
        SourceRoot.Jvm -> "jvm/nested/Handlers.scala",
        SourceRoot.TestJs -> "test-js/PageSpec.scala"
      )
    )
    assert(snapshot.hasMarker(ObligationMarker.contractTest("home")))
    assert(!snapshot.hasMarker(ObligationMarker.pending("OutsideRoots")))
    assertEquals(
      snapshot.in(Set(SourceRoot.Jvm)).flatMap(_.markedLines),
      List(MarkedLine(2, ObligationMarker.pending("LeadHandler")))
    )
  }
