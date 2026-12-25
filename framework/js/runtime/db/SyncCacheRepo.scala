package marcel.runtime.db

import cats.effect.IO
import io.circe.{Decoder, Encoder}
import io.circe.parser.decode
import io.circe.syntax.*
import marcel.sync.*
import marcel.runtime.AppBasePath
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger, AtomicReference}
import scala.scalajs.js
import scala.scalajs.js.timers.{SetTimeoutHandle, clearTimeout, setTimeout}

/** Persists a historical authorized view under its browser identity and schema. */
private[marcel] object SyncCacheRepo:
  private val StoreName = "kv"
  private val RecordKey = "state"
  private val PersistWindowMs = 1500.0

  private def isAvailable: Boolean =
    js.typeOf(js.Dynamic.global.indexedDB) != "undefined" && js.Dynamic.global.indexedDB != null

  private def dbName: String = s"marcel-sync:${AppBasePath.current}"

  private def withStore(mode: String, isCurrent: () => Boolean = () => true)(
      use: js.Dynamic => Unit
  )(onFail: () => Unit): Unit =
    if !isAvailable then onFail()
    else
      try
        val open = js.Dynamic.global.indexedDB.open(dbName, 1)
        open.onupgradeneeded = { (_: js.Any) =>
          val _ = open.result.createObjectStore(StoreName)
        }: js.Function1[js.Any, Unit]
        open.onerror = { (_: js.Any) => onFail() }: js.Function1[js.Any, Unit]
        open.onsuccess = { (_: js.Any) =>
          val database = open.result
          try
            if !isCurrent() then
              val _ = database.close()
              onFail()
            else
              val transaction = database.transaction(StoreName, mode)
              val close: js.Function1[js.Any, Unit] = _ =>
                val _ = database.close()
              transaction.oncomplete = close
              transaction.onabort = close
              use(transaction.objectStore(StoreName))
          catch
            case _: Throwable =>
              val _ = database.close()
              onFail()
        }: js.Function1[js.Any, Unit]
      catch case _: Throwable => onFail()

  private def readRecord(isCurrent: () => Boolean)(callback: Option[String] => Unit): Unit =
    withStore("readonly", isCurrent) { store =>
      val request = store.get(RecordKey)
      request.onsuccess = { (_: js.Any) =>
        val value = request.result
        if js.isUndefined(value) || value == null then callback(None)
        else if js.typeOf(value) == "string" then callback(Some(value.asInstanceOf[String]))
        else callback(None)
      }: js.Function1[js.Any, Unit]
      request.onerror = { (_: js.Any) => callback(None) }: js.Function1[js.Any, Unit]
    }(() => callback(None))

  private def writeRecord(value: String, owner: Int): Unit =
    withStore("readwrite") { store =>
      if owner == generation.get() then
        val _ = store.put(value, RecordKey)
    }(() => ())

  private def deleteRecord(owner: Int, expected: Option[String] = None): Unit =
    withStore("readwrite") { store =>
      if owner == generation.get() then
        expected match
          case None =>
            val _ = store.delete(RecordKey)
          case Some(text) =>
            val request = store.get(RecordKey)
            request.onsuccess = { (_: js.Any) =>
              if owner == generation.get() && js.typeOf(request.result) == "string" &&
                request.result.asInstanceOf[String] == text
              then
                val _ = store.delete(RecordKey)
            }: js.Function1[js.Any, Unit]
    }(() => ())

  /** Invalid and previous-format records are misses and are removed if still current. */
  def load[A: Decoder](
      identity: SyncIdentity,
      schemaHash: SyncSchemaHash
  ): IO[Option[SyncCacheRecordV2[A]]] =
    val owner = generation.get()
    IO.async { callback =>
      IO {
        val isCancelled = new AtomicBoolean(false)
        if owner != generation.get() then callback(Right(None))
        else
          readRecord(() => !isCancelled.get() && owner == generation.get()) { result =>
            if !isCancelled.get() then
              result match
                case None => callback(Right(None))
                case Some(text) if owner == generation.get() =>
                  val parsed = decode[SyncCacheRecordV2[A]](text).toOption
                    .flatMap(record =>
                      SyncCacheProjection.validate(record, identity, schemaHash).toOption
                    )
                  if parsed.isEmpty then deleteRecord(owner, Some(text))
                  callback(Right(parsed))
                case Some(_) => callback(Right(None))
          }
        Some(IO(isCancelled.set(true)))
      }
    }

  private val pendingWrite = new AtomicReference(Option.empty[() => String])
  private val timer = new AtomicReference(Option.empty[SetTimeoutHandle])
  private val generation = new AtomicInteger()

  /** Coalesces writes; clearing also invalidates effects created but not yet executed. */
  def persist[A: Encoder](record: => SyncCacheRecordV2[A]): IO[Unit] =
    val owner = generation.get()
    IO {
      if owner == generation.get() && isAvailable then
        pendingWrite.set(Some(() => record.asJson.noSpaces))
        if timer.get().isEmpty then
          timer.set(Some(setTimeout(PersistWindowMs) {
            timer.set(None)
            try pendingWrite.get().foreach(render => writeRecord(render(), owner))
            catch case _: Throwable => ()
            pendingWrite.set(None)
          }))
    }

  /** Cancels delayed writes before removing the previous identity's record. */
  def clear(): Unit =
    val owner = generation.incrementAndGet()
    timer.get().foreach(clearTimeout)
    timer.set(None)
    pendingWrite.set(None)
    deleteRecord(owner)
