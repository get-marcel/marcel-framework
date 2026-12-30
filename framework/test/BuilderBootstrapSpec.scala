package marcel.test

import marcel.appaccess.BuilderBootstrap
import marcel.core.RefTo
import marcel.read.TypedDb
import marcel.testkit.{TestDb, row}
import marcel.values.Email
import munit.FunSuite

import java.time.Instant

class BuilderBootstrapSpec extends FunSuite:

  test("the builder's email is known once the bootstrap completed"):
    val email = Email.unsafe("builder@x.com")
    val bootstrap =
      BuilderBootstrap(RefTo("bootstrap-1"), Instant.EPOCH, Instant.EPOCH, builderEmail = email)
    assertEquals(BuilderBootstrap.builderEmail(using TypedDb.detached[Any](Map.empty)), None)
    assertEquals(
      BuilderBootstrap.builderEmail(using
        TestDb.of[(bootstraps: BuilderBootstrap)](row(bootstrap))
      ),
      Some(email)
    )
