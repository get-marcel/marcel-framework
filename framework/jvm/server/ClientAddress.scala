package marcel.server

import cats.effect.IO
import com.comcast.ip4s.{Cidr, IpAddress, Ipv4Address, Ipv6Address}
import org.http4s.Request
import org.typelevel.ci.CIString

enum ClientAddress:
  case Attributed(network: Cidr[IpAddress])

  // Shared buckets may throttle callers, but must never refuse them.
  case Shared(label: String)

  def key: String = this match
    case Attributed(network) => network.toString
    case Shared(label) => label

  def isAttributed: Boolean = this match
    case Attributed(_) => true
    case Shared(_) => false

object ClientAddress:
  private val XForwardedFor = CIString("X-Forwarded-For")

  // IPv6 uses /64 buckets because one household can use many addresses.
  private val Ipv4PrefixBits: Int = 32
  private val Ipv6PrefixBits: Int = 64

  // Count trusted hops from the right; the leftmost entry is caller-controlled.
  def of(req: Request[IO], trustedProxyHops: Int): ClientAddress =
    forwardedChain(req) match
      case Nil => fromPeer(req)
      case entries =>
        val index = math.max(0, entries.length - math.max(1, trustedProxyHops))
        entries
          .lift(index)
          .flatMap(IpAddress.fromString)
          .map(address => Attributed(bucketOf(address)))
          .getOrElse(fromPeer(req))

  def bucketOf(address: IpAddress): Cidr[IpAddress] =
    // Normalize CIDRs so addresses in one prefix share a limiter key.
    address match
      case v4: Ipv4Address => Cidr(v4, Ipv4PrefixBits).normalized
      case v6: Ipv6Address =>
        // Preserve mapped IPv4 prefixes before applying the IPv6 /64 bucket.
        v6.collapseMappedV4 match
          case mapped: Ipv4Address => Cidr(mapped, Ipv4PrefixBits).normalized
          case native: Ipv6Address => Cidr(native, Ipv6PrefixBits).normalized

  // Never cap this chain; fallback could throttle callers via the proxy.
  private def forwardedChain(req: Request[IO]): List[String] =
    req.headers
      .get(XForwardedFor)
      .toList
      .flatMap(_.toList)
      .flatMap(_.value.split(',').toList)
      .map(_.trim)
      .filter(_.nonEmpty)

  private def fromPeer(req: Request[IO]): ClientAddress =
    // Behind the router, its peer address is shared by all app clients.
    req.remote.map(socket => Shared(bucketOf(socket.host).toString)).getOrElse(Shared("unknown"))
