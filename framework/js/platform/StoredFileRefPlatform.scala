package marcel.platform

import marcel.entity.*
import marcel.native.*

trait StoredFileRefPlatform:
  extension (file: StoredFileRef)
    /** The app-relative URL that serves the file, such as an `img` `src`. */
    def url: String = StoredFileRoute.contentUrl(StoredFileRoute.Mount, StoredFileRef.keyOf(file))
