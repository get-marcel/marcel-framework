package marcel.handlers

import marcel.core.*
import marcel.entity.*

/** A declared upload: the framework stores its content at `file`'s key before the batch that
  * returns `draft` commits.
  */
final case class FileUpload private[marcel] (file: StoredFileRef, draft: EventDraft)
