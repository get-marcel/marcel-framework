package marcel.test

import marcel.native.StoredFileRoute
import munit.FunSuite

class StoredFileRouteSpec extends FunSuite:

  test("a stored file's URL below the page-relative mount encodes each segment") {
    assertEquals(
      StoredFileRoute.contentUrl(StoredFileRoute.Mount, "recibos/maio 2026/nota#1.pdf"),
      "__marcel/files/content/recibos/maio%202026/nota%231.pdf"
    )
  }

  test("a mount the router serves the app under keeps its prefix, with one slash") {
    assertEquals(
      StoredFileRoute.contentUrl("/apps/app-1/__marcel/files/", "uploads/café.png"),
      "/apps/app-1/__marcel/files/content/uploads/caf%C3%A9.png"
    )
  }
