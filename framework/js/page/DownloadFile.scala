package marcel.page

import java.util.Base64
import marcel.codec.*
import marcel.values.*

/** A text `DownloadFile` is saved as UTF-8. */
enum TextMediaType:
  case Calendar, Csv, Tsv, Json, PlainText, Markdown, Html, Xml, VCard, Svg

  private[marcel] def mimeType: String = this match
    case Calendar => "text/calendar"
    case Csv => "text/csv"
    case Tsv => "text/tab-separated-values"
    case Json => "application/json"
    case PlainText => "text/plain"
    case Markdown => "text/markdown"
    case Html => "text/html"
    case Xml => "application/xml"
    case VCard => "text/vcard"
    case Svg => "image/svg+xml"

enum BinaryMediaType:
  case Pdf, Png, Jpeg, Zip, Other

  private[marcel] def mimeType: String = this match
    case Pdf => "application/pdf"
    case Png => "image/png"
    case Jpeg => "image/jpeg"
    case Zip => "application/zip"
    case Other => "application/octet-stream"

enum DownloadContent:
  case Text(text: String, mediaType: TextMediaType)
  case Bytes(bytes: IArray[Byte], mediaType: BinaryMediaType)

/** Encoded into the link once per value: build a large file in `update`, not `view`. */
final case class DownloadFile(fileName: NonEmptyString, content: DownloadContent):
  private[marcel] lazy val dataUrl: String = content match
    case DownloadContent.Text(text, mediaType) =>
      s"data:${mediaType.mimeType};charset=utf-8,${PercentEncoding.encode(text)}"
    case DownloadContent.Bytes(bytes, mediaType) =>
      val encodedBytes = Base64.getEncoder.encodeToString(IArray.genericWrapArray(bytes).toArray)
      s"data:${mediaType.mimeType};base64,$encodedBytes"
