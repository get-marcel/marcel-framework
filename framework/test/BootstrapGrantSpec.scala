package marcel.test

import java.time.Instant

import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.values.*
import marcel.auth.{BootstrapGrant, BootstrapResponse}
import munit.FunSuite
import sttp.model.headers.CookieValueWithMeta
import sttp.tapir.DecodeResult

class BootstrapGrantSpec extends FunSuite:

  private val owner = User(
    id = RefTo[User]("0190a7c2-0000-7000-8000-000000000001"),
    createdAt = Instant.ofEpochMilli(1791240381042L),
    updatedAt = Instant.ofEpochMilli(1791240381042L),
    email = Email.unsafe("owner@example.com"),
    isActive = true,
    scopes = PermissionScopes(Set(PermissionScope.MarcelAdmin))
  )

  private val session = CookieValueWithMeta.unsafeApply("jwt-1", httpOnly = true)

  test("a signed-in grant writes its session token in the body and the cookie") {
    assertEquals(
      BootstrapGrant.toWire(BootstrapGrant.SignedIn(owner, session)),
      (BootstrapResponse.SignedIn(owner, "jwt-1"), Some(session))
    )
  }

  test("a claimed grant writes no session cookie") {
    assertEquals(
      BootstrapGrant.toWire(BootstrapGrant.Claimed(owner)),
      (BootstrapResponse.Claimed(owner), None)
    )
  }

  test("each grant reads back from what it writes") {
    List(BootstrapGrant.SignedIn(owner, session), BootstrapGrant.Claimed(owner)).foreach { grant =>
      assertEquals(
        BootstrapGrant.fromWire.tupled(BootstrapGrant.toWire(grant)),
        DecodeResult.Value(grant)
      )
    }
  }

  test("a cookie that does not match the body is not a grant") {
    val otherSession = CookieValueWithMeta.unsafeApply("jwt-2")
    List(
      (BootstrapResponse.SignedIn(owner, "jwt-1"), None),
      (BootstrapResponse.SignedIn(owner, "jwt-1"), Some(otherSession)),
      (BootstrapResponse.Claimed(owner), Some(session))
    ).foreach { (response, cookie) =>
      assert(
        BootstrapGrant.fromWire(response, cookie).isInstanceOf[DecodeResult.Mismatch],
        s"$response with $cookie"
      )
    }
  }
