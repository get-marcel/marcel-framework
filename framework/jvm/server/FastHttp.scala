package marcel.server

import io.netty.handler.codec.DateFormatter
import io.netty.handler.codec.http.{DefaultHttpHeadersFactory, HttpHeaders, HttpRequest}
import org.http4s.*
import org.typelevel.ci.CIString

import java.util.Date
import java.util.concurrent.ConcurrentHashMap

/** The same conversions as `HttpExchanges`, with what repeats kept. */
private[server] object FastHttp:
  private val names = ConcurrentHashMap[String, CIString]()

  def nameOf(name: String): CIString =
    val known = names.get(name)
    if known != null then known
    else
      val made = CIString(name)
      // Clients choose the names, so the map must not grow with them.
      if names.size < 512 && name.length < 64 then names.put(name, made): Unit
      made

  private val isPlain = Array.tabulate(128)(c => c.toChar.isLetterOrDigit || "-._~".indexOf(c) >= 0)

  /** The address when it needs no decoding, or `null` for the full parser. */
  def plainTarget(raw: String): Uri | Null =
    val length = raw.length
    if length == 0 || raw.charAt(0) != '/' then null
    else
      var index = 1
      var start = 1
      val segments = Vector.newBuilder[Uri.Path.Segment]
      var isOdd = false
      var query = -1
      while index < length && query < 0 && !isOdd do
        val c = raw.charAt(index)
        if c == '/' then
          if index == start then isOdd = true
          segments += Uri.Path.Segment.encoded(raw.substring(start, index))
          start = index + 1
        else if c == '?' then query = index
        else if c >= 128 || !isPlain(c) then isOdd = true
        index += 1
      if isOdd then null
      else
        val end = if query < 0 then length else query
        val path =
          if end == 1 then Uri.Path.Root
          else if start == end then
            Uri.Path(segments.result(), absolute = true, endsWithSlash = true)
          else
            segments += Uri.Path.Segment.encoded(raw.substring(start, end))
            Uri.Path(segments.result(), absolute = true, endsWithSlash = false)
        if query < 0 then Uri(path = path)
        else if (query + 1 until length).forall { at =>
            val c = raw.charAt(at)
            c < 128 && (isPlain(c) || c == '=' || c == '&')
          } && length > query + 1
        then Uri(path = path, query = Query.unsafeFromString(raw.substring(query + 1)))
        else null

  def headersOf(head: HttpRequest): Headers =
    val all = List.newBuilder[Header.Raw]
    val entries = head.headers.iteratorAsString()
    while entries.hasNext do
      val entry = entries.next()
      all += Header.Raw(nameOf(entry.getKey), entry.getValue)
    Headers(all.result())

  @volatile private var written = (0L, "")
  private def date: String =
    val second = System.currentTimeMillis / 1000
    val last = written
    if last(0) == second then last(1)
    else
      val text = DateFormatter.format(Date())
      written = (second, text)
      text

  def freshHeaders(): HttpHeaders =
    DefaultHttpHeadersFactory.headersFactory
      .withValidation(false)
      .newHeaders()
      .add("Date", date)

  private val validNames = ConcurrentHashMap[CIString, String]()
  private def validName(header: Header.Raw): String | Null =
    val known = validNames.get(header.name)
    if known != null then known
    else if header.isNameValid then
      if validNames.size < 512 then validNames.put(header.name, header.name.toString): Unit
      header.name.toString
    else null

  def nettyHeaders(headers: Headers): HttpHeaders =
    val converted = DefaultHttpHeadersFactory.headersFactory.withValidation(false).newHeaders()
    var rest = headers.headers
    while rest.nonEmpty do
      val header = rest.head
      val name = validName(header)
      if name != null then converted.add(name, singleLine(header.value)): Unit
      rest = rest.tail
    if !converted.contains("Date") then converted.add("Date", date): Unit
    converted

  private def singleLine(value: String): String =
    if value.indexOf('\r') < 0 && value.indexOf('\n') < 0 && value.indexOf('\u0000') < 0 then value
    else value.replace('\r', ' ').replace('\n', ' ').replace('\u0000', ' ')

  /** `headers` with `added` in place of any of the same names. */
  def put(headers: Headers, added: List[Header.Raw]): Headers =
    val kept = headers.headers.filterNot(old => added.exists(_.name == old.name))
    Headers(kept ::: added)
