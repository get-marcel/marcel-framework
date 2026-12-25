package marcel.runtime.files

import marcel.runtime.*

import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.handlers.*

import cats.data.EitherT
import cats.effect.IO
import cats.syntax.all.*
import com.github.f4b6a3.uuid.UuidCreator
import io.circe.Json
import marcel.effects.{FileStorageBackend, IdempotentWriteEffect, PortFailure}
import marcel.effects.FileStorageBackend.{WriteError, WriteMode}
import marcel.i18n.{FrameworkCopy, Message}
import org.http4s.MediaType

import java.nio.charset.StandardCharsets
import java.text.{BreakIterator, Normalizer}
import java.time.Instant
import java.util.UUID
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.duration.*
import scala.util.Try

private[marcel] object StoredFileUploads:

  val KeyPrefix = "marcel-uploads"
  private val MaxLockedRounds = 3
  private val MaxWrites = 3
  private val WriteRetryDelay = 250.millis

  enum Refusal:
    case NotPerformed(problem: String)
    case StorageMissing
    case WriteFailed(failure: PortFailure[WriteError])
    case Conflict

    def toOperationError: OperationError = this match
      case NotPerformed(problem) =>
        OperationError.defect(DefectCode.FileUploadNotPerformed, problem)
      case StorageMissing =>
        OperationError.defect(
          DefectCode.FileStorageMissing,
          "this app has no file storage configured"
        )
      case WriteFailed(failure) =>
        OperationError.Form(
          FrameworkErrors.FileUploadFailed,
          Message(FrameworkCopy.fileUploadFailed),
          Some(failure.toString)
        )
      case Conflict =>
        OperationError.Conflict(
          field = None,
          code = FrameworkErrors.FileUploadConflict,
          message = Message(FrameworkCopy.fileUploadConflict)
        )

    def toRejection: CommandRejectedError = CommandRejectedError(List(toOperationError))

  enum LockedRound[+R]:
    case Done(result: R)
    case Unwritten(drafts: List[EventDraft], refuse: Refusal => IO[R])

  final case class UploadKey private (id: UUID, name: UploadKey.Name):
    def path: String = s"$KeyPrefix/$id/$name"
    def uploadedAt: Instant = Instant.ofEpochMilli(id.getMostSignificantBits >>> 16)
    def file: StoredFileRef =
      StoredFileRef.fromKey(path).fold(problem => throw IllegalStateException(problem), identity)

  object UploadKey:
    private val RfcVariant = 2
    private val MaxNameBytes = 128
    private val MaxExtensionChars = 16
    private val FallbackName = "file"
    private val MarkTypes: Set[Int] =
      Set(Character.NON_SPACING_MARK, Character.COMBINING_SPACING_MARK, Character.ENCLOSING_MARK)
        .map(_.toInt)

    opaque type Name = String

    object Name:
      def of(content: FileContent): Name =
        val cleaned = Some(clean(content.fileName)).filter(_.nonEmpty).getOrElse(FallbackName)
        capped(
          missingExtension(cleaned, content).fold(cleaned)(extension => s"$cleaned.$extension")
        )

      def parse(segment: String): Option[Name] = Option.when(isName(segment))(segment)

    def minted(name: Name): UploadKey = UploadKey(UuidCreator.getTimeOrderedEpoch(), name)

    def parse(path: String): Option[UploadKey] =
      path.split("/", -1) match
        case Array(KeyPrefix, idText, segment) =>
          val id = Try(UUID.fromString(idText)).toOption
            .filter(id => id.version == 7 && id.variant == RfcVariant && id.toString == idText)
          (id, Name.parse(segment)).mapN(UploadKey(_, _))
        case _ => None

    private def isName(text: String): Boolean =
      text.nonEmpty && utf8Bytes(text) <= MaxNameBytes && text.codePoints.allMatch(isKept(_)) &&
        Normalizer.isNormalized(text, Normalizer.Form.NFC) && !isTrimmedLead(text.head) &&
        !Character.isWhitespace(text.last)

    private def clean(raw: String): String =
      val kept = raw.codePoints.filter(isKept).toArray
      Normalizer
        .normalize(String(kept, 0, kept.length), Normalizer.Form.NFC)
        .dropWhile(isTrimmedLead)
        .stripTrailing

    private def isKept(codePoint: Int): Boolean =
      Character.isLetterOrDigit(codePoint) || " .-_()".indexOf(codePoint) >= 0 ||
        MarkTypes.contains(Character.getType(codePoint))

    private def isTrimmedLead(char: Char): Boolean = char == '.' || char == ' '

    private def missingExtension(name: String, content: FileContent): Option[String] =
      if extensionOf(name).exists(MediaType.forExtension(_).isDefined) then None
      else
        declaredMediaType(content)
          .flatMap(declared => MediaType.all.get((declared.mainType, declared.subType)))
          .filterNot(_ == MediaType.application.`octet-stream`)
          .flatMap(_.fileExtensions.headOption)
          .filter(_.forall(char => (char >= 'a' && char <= 'z') || (char >= '0' && char <= '9')))

    private def capped(name: String): String =
      if utf8Bytes(name) <= MaxNameBytes then name
      else
        val suffix = extensionOf(name).filter(_.length <= MaxExtensionChars).fold("")("." + _)
        val stem = name.dropRight(suffix.length)
        val budget = MaxNameBytes - utf8Bytes(suffix)
        val graphemes = BreakIterator.getCharacterInstance
        graphemes.setText(stem)
        val cut = Iterator
          .continually(graphemes.next)
          .takeWhile(end =>
            end != BreakIterator.DONE && utf8Bytes(stem.substring(0, end)) <= budget
          )
          .foldLeft(0)((_, end) => end)
        Some(stem.take(cut).stripTrailing).filter(_.nonEmpty).getOrElse(FallbackName) + suffix

    private def utf8Bytes(text: String): Int = text.getBytes(StandardCharsets.UTF_8).length

  final class InFlight:
    private val keys = ConcurrentHashMap.newKeySet[UploadKey]()
    def contains(key: UploadKey): Boolean = keys.contains(key)
    private[StoredFileUploads] def add(file: StoredFileRef): Unit =
      UploadKey.parse(StoredFileRef.keyOf(file)).foreach(keys.add)
    private[StoredFileUploads] def remove(file: StoredFileRef): Unit =
      UploadKey.parse(StoredFileRef.keyOf(file)).foreach(keys.remove)

  final class FileFields private (namesByEntity: Map[EntityName, Set[String]]):
    def nonEmpty: Boolean = namesByEntity.nonEmpty

    def keysIn(rows: RawDb): Set[UploadKey] =
      namesByEntity.iterator.flatMap { (entity, names) =>
        rows
          .getOrElse(entity, Map.empty)
          .valuesIterator
          .flatMap(row => names.iterator.flatMap(row.get).flatMap(_.asString))
          .flatMap(UploadKey.parse)
      }.toSet

    def isStoredBy(batch: List[EventDraft], file: StoredFileRef): Boolean =
      val key = Json.fromString(StoredFileRef.keyOf(file))
      def holds(entity: EntityName, data: Map[String, Json]): Boolean =
        namesByEntity.get(entity).exists(_.exists(name => data.get(name).contains(key)))
      batch.exists {
        case EventDraft.EntityCreated(entity, data, _) => holds(entity, data)
        case EventDraft.FieldUpdated(entity, _, data, _) => holds(entity, data)
        case _ => false
      }

  object FileFields:
    def of(entities: Iterable[EntityDef[?]]): FileFields =
      FileFields(
        entities
          .map(entity =>
            entity.name -> entity.fields.collect { case (name, FieldDef.File(_)) => name }.toSet
          )
          .filter((_, names) => names.nonEmpty)
          .toMap
      )

  private final case class Upload(file: StoredFileRef, content: FileContent):
    val stored: Stored =
      Stored(content.bytes, declaredMediaType(content).orElse(FileStorageBackend.nameType(file)))

  private final case class Stored(bytes: Vector[Byte], mediaType: Option[MediaType])

  private final case class Declaration(key: UploadKey, upload: Upload)

  private final case class Evaluation(earlier: Vector[UploadKey], declared: Vector[Declaration])

  private val current = new ThreadLocal[Evaluation]

  // One per command invocation or job attempt: Replace reaches only its own keys.
  final class Ledger private (inFlight: InFlight, fileFields: FileFields):
    private val latest = AtomicReference(Vector.empty[UploadKey])
    private val stored = AtomicReference(Map.empty[StoredFileRef, Stored])
    private val written = AtomicReference(Set.empty[StoredFileRef])

    def evaluate[A](body: => A)(batchOf: A => List[EventDraft]): Either[Refusal, A] =
      val enclosing = current.get
      current.set(Evaluation(latest.get, Vector.empty))
      val (result, declared) =
        try
          val result = body
          (result, current.get.declared)
        finally current.set(enclosing)
      latest.set(declared.map(_.key))
      mismatch(declared.map(_.upload).toSet, batchOf(result), fileFields).toLeft(result)

    // Callers run this outside the writer lock.
    def perform(
        drafts: List[EventDraft],
        storage: Option[FileStorageBackend]
    ): IO[Either[Refusal, List[EventDraft]]] =
      unwritten(drafts)
        .traverse_(upload => EitherT(write(upload, storage, attempt = 1)))
        .value
        .map(_.as(withoutUploads(drafts)))

    def committable(drafts: List[EventDraft]): Option[List[EventDraft]] =
      Option.when(unwritten(drafts).isEmpty)(withoutUploads(drafts))

    def converge[R](storage: Option[FileStorageBackend])(locked: IO[LockedRound[R]]): IO[R] =
      def round(attempt: Int): IO[R] = locked.flatMap {
        case LockedRound.Done(result) => IO.pure(result)
        case LockedRound.Unwritten(_, refuse) if attempt >= MaxLockedRounds =>
          refuse(Refusal.Conflict)
        case LockedRound.Unwritten(drafts, refuse) =>
          perform(drafts, storage).flatMap {
            case Right(_) => round(attempt + 1)
            case Left(refusal) => refuse(refusal)
          }
      }
      round(1)

    private def release(): Unit = written.get.foreach(inFlight.remove)

    private def unwritten(drafts: List[EventDraft]): List[Upload] =
      uploadsIn(drafts).distinct.filterNot(upload =>
        stored.get.get(upload.file).contains(upload.stored)
      )

    private def write(
        upload: Upload,
        storage: Option[FileStorageBackend],
        attempt: Int
    ): IO[Either[Refusal, Unit]] =
      storage match
        case None => IO.pure(Left(Refusal.StorageMissing))
        case Some(backend) =>
          given IdempotentWriteEffect = IdempotentWriteEffect(None)
          val mode =
            if stored.get.contains(upload.file) then WriteMode.Replace else WriteMode.CreateNew
          // A sweep that lists the key must find it in flight.
          IO {
            written.getAndUpdate(_ + upload.file): Unit
            inFlight.add(upload.file)
          } *> IO
            .blocking(
              backend.put_!(
                upload.file,
                upload.content.bytes.toArray,
                upload.stored.mediaType,
                mode
              )
            )
            .flatMap {
              case Right(_) =>
                IO(stored.getAndUpdate(_.updated(upload.file, upload.stored))).as(Right(()))
              case Left(known @ PortFailure.Known(_)) => IO.pure(Left(Refusal.WriteFailed(known)))
              case Left(_) if attempt < MaxWrites =>
                IO.sleep(WriteRetryDelay) *> write(upload, storage, attempt + 1)
              case Left(failure) => IO.pure(Left(Refusal.WriteFailed(failure)))
            }

  object Ledger:
    def scoped[A](inFlight: InFlight, fileFields: FileFields)(use: Ledger => IO[A]): IO[A] =
      IO(new Ledger(inFlight, fileFields)).bracket(use)(ledger => IO(ledger.release()))

  def declare(content: FileContent): FileUpload =
    val evaluation = Option(current.get).getOrElse(
      throw IllegalStateException(
        "StoredFileRef.upload runs only while a command or webhook handler, a job or event " +
          "handler, or a tracked effect's onSucceeded runs"
      )
    )
    val name = UploadKey.Name.of(content)
    val key = evaluation.earlier
      .lift(evaluation.declared.size)
      .filter(_.name == name)
      .getOrElse(UploadKey.minted(name))
    val upload = Upload(key.file, content)
    current.set(evaluation.copy(declared = evaluation.declared :+ Declaration(key, upload)))
    FileUpload(upload.file, EventDraft.FileUploadRequested(upload.file, content))

  def unperformedErrors(drafts: List[EventDraft]): List[OperationError] =
    Option
      .when(containsUpload(drafts))(
        Refusal
          .NotPerformed("only the handler call that declared a file upload can return its draft")
          .toOperationError
      )
      .toList

  private def mismatch(
      declared: Set[Upload],
      batch: List[EventDraft],
      fileFields: FileFields
  ): Option[Refusal] =
    val returned = uploadsIn(batch).toSet
    val problem =
      if batch.exists(draft => containsUpload(scheduledDrafts(draft))) then
        Some("a file upload cannot be scheduled: store its file in the batch that declares it")
      else if !returned.subsetOf(declared) then
        Some("the batch returns a file upload that this handler call did not declare")
      else if batch.nonEmpty && !declared.subsetOf(returned) then
        Some("the batch leaves out a declared file upload: return its draft with its file")
      else if batch.nonEmpty && !declared.forall(upload =>
          fileFields.isStoredBy(batch, upload.file)
        )
      then Some("the batch does not store a declared file upload in an entity's file field")
      else None
    problem.map(Refusal.NotPerformed(_))

  private def uploadsIn(drafts: List[EventDraft]): List[Upload] =
    drafts.collect { case EventDraft.FileUploadRequested(file, content) => Upload(file, content) }

  private def withoutUploads(drafts: List[EventDraft]): List[EventDraft] =
    drafts.filterNot(_.isInstanceOf[EventDraft.FileUploadRequested])

  private def containsUpload(drafts: List[EventDraft]): Boolean =
    drafts.exists(draft =>
      draft.isInstanceOf[EventDraft.FileUploadRequested] || containsUpload(scheduledDrafts(draft))
    )

  private def scheduledDrafts(draft: EventDraft): List[EventDraft] = draft match
    case scheduled: EventDraft.DelayedEmission => scheduled.drafts
    case scheduled: EventDraft.DelayedEmissionAfter => scheduled.drafts
    case scheduled: EventDraft.CronScheduled => scheduled.drafts
    case scheduled: EventDraft.CronScheduledAfter => scheduled.drafts
    case _ => Nil

  private def declaredMediaType(content: FileContent): Option[MediaType] =
    content.mediaType.flatMap(raw => MediaType.parse(raw).toOption)

  private def extensionOf(name: String): Option[String] =
    val dot = name.lastIndexOf('.')
    Option.when(dot > 0 && dot < name.length - 1)(name.substring(dot + 1))
