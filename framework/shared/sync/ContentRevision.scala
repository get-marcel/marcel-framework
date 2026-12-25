package marcel.sync

import io.circe.{Codec, Decoder, Encoder}

/** The lowercase hex SHA-256 of a served body, used as its entity tag. */
private[marcel] opaque type ContentRevision = String

private[marcel] object ContentRevision:
  private val HexDigits = "0123456789abcdef"
  private val Sha256Bytes = 32
  private val ContentCodingSuffixes = List("-gzip", "-zstd", "-br")

  def fromSha256(digest: Array[Byte]): ContentRevision =
    require(digest.length == Sha256Bytes, s"a SHA-256 digest has $Sha256Bytes bytes")
    digest.map(byte => s"${HexDigits((byte >> 4) & 0xf)}${HexDigits(byte & 0xf)}").mkString

  def parse(raw: String): Option[ContentRevision] =
    Option.when(raw.length == Sha256Bytes * 2 && raw.forall(HexDigits.contains(_)))(raw)

  /** Reads the revision from a strong or weak ETag, ignoring a `-gzip`, `-zstd` or `-br` suffix
    * that a compressing proxy appends to the tag.
    */
  def fromEntityTag(header: String): Option[ContentRevision] =
    val quoted = header.stripPrefix("W/")
    if quoted.length >= 2 && quoted.startsWith("\"") && quoted.endsWith("\"") then
      val tag = quoted.substring(1, quoted.length - 1)
      parse(ContentCodingSuffixes.find(tag.endsWith).fold(tag)(tag.stripSuffix))
    else None

  extension (revision: ContentRevision) def value: String = revision

  given Codec[ContentRevision] = Codec.from(
    Decoder[String].emap(raw => parse(raw).toRight(s"not a content revision: '$raw'")),
    Encoder[String]
  )
