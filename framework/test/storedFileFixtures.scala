package marcel.test

import marcel.entity.StoredFileRef
import marcel.effects.FileStorageBackend.{WriteError, WriteMode}
import marcel.effects.{
  FileStorageBackend,
  FileStorageError,
  IdempotentWriteEffect,
  ReadEffect,
  InMemoryFileStorage,
  PortFailure
}
import org.http4s.MediaType

def fileAt(key: String): StoredFileRef =
  StoredFileRef.fromKey(key).fold(problem => throw IllegalArgumentException(problem), identity)

class ForwardingFileStorage extends FileStorageBackend:
  protected val files = new InMemoryFileStorage

  def storedKeys: List[String] = files.storedKeys

  def bytesOf(file: StoredFileRef): Option[Vector[Byte]] = files.bytesOf(file)

  override private[marcel] def put_!(
      file: StoredFileRef,
      bytes: Array[Byte],
      contentType: Option[MediaType],
      mode: WriteMode
  )(using IdempotentWriteEffect): Either[PortFailure[WriteError], Unit] =
    files.put_!(file, bytes, contentType, mode)

  def read_!(file: StoredFileRef)(using
      ReadEffect
  ): Either[PortFailure[FileStorageError], Array[Byte]] = files.read_!(file)

  override private[marcel] def delete_!(file: StoredFileRef)(using
      IdempotentWriteEffect
  ): Either[PortFailure[FileStorageBackend.CleanupError], Unit] = files.delete_!(file)

  override private[marcel] def listUploads_!(using
      ReadEffect
  ): Either[PortFailure[FileStorageBackend.CleanupError], List[String]] = files.listUploads_!

  def url(file: StoredFileRef): String = files.url(file)
