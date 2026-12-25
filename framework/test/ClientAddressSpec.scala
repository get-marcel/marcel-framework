package marcel.test

import cats.effect.IO
import com.comcast.ip4s.{IpAddress, Ipv4Address, Ipv6Address, SocketAddress, Port}
import marcel.server.*
import munit.FunSuite
import org.http4s.*
import org.http4s.implicits.*
import org.typelevel.ci.CIString

/** Reading the client's network off a proxied request.
  *
  * The trap this exists to avoid: `X-Forwarded-For`'s LEFTMOST entry is whatever the caller typed,
  * so a limiter keyed on it is defeated by a header. The chain is therefore read from the RIGHT,
  * counting back a configured number of trusted hops — Caddy + app-router in production, the router
  * alone in dev.
  */
class ClientAddressSpec extends FunSuite:

  private val routerPeer =
    SocketAddress(IpAddress.fromString("127.0.0.1").get, Port.fromInt(51234).get)

  private def request(
      forwardedFor: Option[String],
      peer: Option[SocketAddress[IpAddress]] = Some(routerPeer)
  ): Request[IO] =
    val base = Request[IO](Method.POST, uri"/__marcel/commands/CancelBooking")
    val withPeer = peer.fold(base)(address =>
      base.withAttribute(
        Request.Keys.ConnectionInfo,
        Request.Connection(routerPeer, address, secure = false)
      )
    )
    forwardedFor.fold(withPeer)(value =>
      withPeer.putHeaders(Header.Raw(CIString("X-Forwarded-For"), value))
    )

  private def keyOf(forwardedFor: String, hops: Int): String =
    ClientAddress.of(request(Some(forwardedFor)), hops).key

  // Counting from the right

  test("dev — one trusted hop, the router's appended peer IS the client"):
    assertEquals(keyOf("203.0.113.7", hops = 1), "203.0.113.7/32")

  test("two trusted hops select the entry left of the last appended peer"):
    assertEquals(keyOf("203.0.113.7, 10.0.0.9", hops = 2), "203.0.113.7/32")

  // The production chain, Cloudflare -> Caddy -> app-router (three hops).
  //
  // Each case is a chain one of those hops actually produces. The hop behaviours were verified
  // against the deployed versions rather than assumed: Cloudflare APPENDS the connecting address
  // to any inbound X-Forwarded-For, Caddy v2.11.4 APPENDS its peer when that peer is in
  // `trusted_proxies` and REPLACES the whole chain when it is not, and the router appends its peer
  // (`RouterForwardedHeadersSpec`).
  test("prod — the browser's address is three from the right"):
    // Cloudflare set `<client>`; Caddy appended its Cloudflare peer; the router appended Caddy.
    assertEquals(keyOf("203.0.113.7, 172.68.1.9, 127.0.0.1", hops = 3), "203.0.113.7/32")

  test("prod — a browser that forges the header only lengthens the chain"):
    // Cloudflare appends rather than replaces, so the forged entry is pushed left and the real
    // client keeps its position relative to the RIGHT. This is the whole reason for counting from
    // that end.
    assertEquals(
      keyOf("evil.forged, 203.0.113.7, 172.68.1.9, 127.0.0.1", hops = 3),
      "203.0.113.7/32"
    )

  test("prod — a caller who bypasses Cloudflare is keyed on their real address, not their forgery"):
    // Caddy does not trust them, and an untrusted peer makes Caddy REPLACE the inbound chain — so
    // whatever they wrote is gone before the router ever sees it, leaving a chain shorter than the
    // configured depth that the fallback resolves to the caller.
    assertEquals(keyOf("198.51.100.4, 127.0.0.1", hops = 3), "198.51.100.4/32")

  test(
    "prod — an unlisted Cloudflare egress range degrades to a coarse bucket, never to a forgery"
  ):
    // A stale `trusted_proxies` list makes that hop untrusted, so Caddy replaces the chain with the
    // Cloudflare egress address. Everyone behind that egress shares a bucket — coarser than
    // intended, but never attacker-controlled.
    assertEquals(keyOf("172.68.1.9, 127.0.0.1", hops = 3), "172.68.1.9/32")

  test("a spoofed leading entry only lengthens the chain; the real client still wins"):
    // The caller sent `X-Forwarded-For: 1.2.3.4`; the router appended the socket peer it saw.
    assertEquals(keyOf("1.2.3.4, 203.0.113.7", hops = 1), "203.0.113.7/32")
    // Even a long forged prefix is inert — the count is from the right, not the left.
    assertEquals(keyOf("1.1.1.1, 2.2.2.2, 3.3.3.3, 203.0.113.7", hops = 1), "203.0.113.7/32")

  test("a chain shorter than the configured depth falls back to its leftmost entry"):
    // Misconfiguration or a request that bypassed the edge. Least-bad available value; the app-wide
    // ceiling is what still bounds guessing when the per-client bucket is spoofable.
    assertEquals(keyOf("203.0.113.7", hops = 2), "203.0.113.7/32")

  // Bucketing

  test("IPv6 buckets per /64 — per-address limiting on IPv6 is decorative"):
    val first = keyOf("2001:db8:abcd:1234::1", hops = 1)
    val second = keyOf("2001:db8:abcd:1234:ffff:ffff:ffff:ffff", hops = 1)
    assertEquals(first, second)
    assertEquals(first, "2001:db8:abcd:1234::/64")

  test("a different IPv6 /64 is a different bucket"):
    assertNotEquals(
      keyOf("2001:db8:abcd:1234::1", hops = 1),
      keyOf("2001:db8:abcd:9999::1", hops = 1)
    )

  test("bucketOf states the rule directly for both families"):
    assertEquals(
      ClientAddress.bucketOf(Ipv4Address.fromString("198.51.100.4").get).toString,
      "198.51.100.4/32"
    )
    assertEquals(
      ClientAddress.bucketOf(Ipv6Address.fromString("2001:db8::5").get).toString,
      "2001:db8::/64"
    )

  // Degenerate inputs

  test("no forwarded header falls back to the socket peer, marked SHARED"):
    val address = ClientAddress.of(request(None), 1)
    assertEquals(address.key, "127.0.0.1/32")
    // Behind the router that peer is the router, i.e. everybody — so it must never be refusable.
    assert(!address.isAttributed)

  test("an unparseable entry falls back to the socket peer rather than keying on garbage"):
    assertEquals(keyOf("not-an-address", hops = 1), "127.0.0.1/32")
    assert(!ClientAddress.of(request(Some("not-an-address")), 1).isAttributed)

  test("neither a chain nor a peer is one shared, non-refusable bucket"):
    val address = ClientAddress.of(request(None, peer = None), 1)
    assertEquals(address.key, "unknown")
    assert(!address.isAttributed)

  test("an address read from the chain at the configured depth is ATTRIBUTED"):
    assert(ClientAddress.of(request(Some("203.0.113.7")), 1).isAttributed)

  test("a very long chain is parsed, not discarded — padding must not collapse the buckets"):
    // Regression. Discarding an over-long chain sent the caller to the socket-peer fallback, which
    // behind the router is ONE refusable bucket for everybody: an attacker who padded this header
    // on every request could have every legitimate client throttled. The header length is theirs
    // to choose, which is what turned a memory guard into the abuse path.
    val padding = List.fill(500)("198.51.100.1").mkString(", ")
    assertEquals(keyOf(padding + ", 203.0.113.7", hops = 1), "203.0.113.7/32")
    assert(ClientAddress.of(request(Some(padding + ", 203.0.113.7")), 1).isAttributed)

  test("two padded chains from different callers stay in different buckets"):
    val padding = List.fill(400)("198.51.100.1").mkString(", ")
    assertNotEquals(
      keyOf(padding + ", 203.0.113.7", hops = 1),
      keyOf(padding + ", 198.51.100.4", hops = 1)
    )

  test("whitespace and empty entries around the separators are tolerated"):
    assertEquals(keyOf("  1.2.3.4 ,, 203.0.113.7  ", hops = 1), "203.0.113.7/32")

  test("a hop count below one is clamped rather than reading past the end of the chain"):
    assertEquals(keyOf("203.0.113.7, 10.0.0.9", hops = 0), "10.0.0.9/32")

  test("an IPv4-mapped IPv6 address buckets as its IPv4 network, not as ::/64"):
    // Regression. `::ffff:a.b.c.d` is an Ipv6Address, so it would take the /64 branch — and the
    // embedded IPv4 lives in the low 32 bits a /64 discards, so EVERY mapped address normalizes to
    // `::/64`. That collapses every IPv4 client into one bucket, which both destroys per-client
    // accounting and lets one caller's guesses refuse everybody else.
    assertEquals(keyOf("::ffff:203.0.113.7", hops = 1), "203.0.113.7/32")
    assertNotEquals(
      keyOf("::ffff:203.0.113.7", hops = 1),
      keyOf("::ffff:198.51.100.4", hops = 1)
    )

  test("a mapped and a plain form of the same address are the same bucket"):
    assertEquals(keyOf("::ffff:203.0.113.7", hops = 1), keyOf("203.0.113.7", hops = 1))
