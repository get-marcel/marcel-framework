package marcel.platform

import marcel.forms.*
import marcel.handlers.*
import marcel.runtime.files.StoredFileUploads

// JVM file URLs depend on the configured FileStorage.
trait StoredFileRefPlatform:

  /** Declares a new stored file holding `content`, under a key the framework chooses. Return
    * `draft` in the batch that stores `file` on an entity; the framework writes the bytes before
    * that batch commits. A batch that stores `file` without `draft`, or returns `draft` without
    * storing `file` in an entity's `StoredFileRef` field, is refused. Replacing a file is a new
    * upload plus a field change. Works in a command or webhook handler, a job or event handler, and
    * a tracked effect's `onSucceeded`; anywhere else it throws.
    *
    * {{{
    * val avatar = StoredFileRef.upload(args.picture)
    * Right(List(avatar.draft, profile.update(_.copy(avatar = Some(avatar.file))).draft))
    * }}}
    */
  def upload(content: FileContent): FileUpload = StoredFileUploads.declare(content)
