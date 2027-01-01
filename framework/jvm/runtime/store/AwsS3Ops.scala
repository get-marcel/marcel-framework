package marcel.runtime.store

import cats.effect.IO
import cats.syntax.all.*
import software.amazon.awssdk.awscore.AwsRequestOverrideConfiguration
import software.amazon.awssdk.services.s3.S3Client

import scala.concurrent.duration.*
import scala.jdk.DurationConverters.*

final class AwsS3Ops private (
    client: S3Client,
    readClient: S3Client,
    bucket: String,
    attemptTimeout: Option[FiniteDuration],
    deadline: Option[RetryDeadline]
) extends S3Ops:
  import software.amazon.awssdk.core.sync.RequestBody
  import software.amazon.awssdk.services.s3.model.*
  import scala.jdk.CollectionConverters.*

  /** Every call bounded only as `client` bounds it. */
  def this(client: S3Client, bucket: String) = this(client, client, bucket, None, None)

  /** Each attempt gets `attemptTimeout`; a `put` also gets 1 s per MB of its body. */
  private[marcel] def this(client: S3Client, bucket: String, attemptTimeout: FiniteDuration) =
    this(client, client, bucket, Some(attemptTimeout), None)

  private[marcel] def this(
      client: S3Client,
      readClient: S3Client,
      bucket: String,
      attemptTimeout: FiniteDuration
  ) = this(client, readClient, bucket, Some(attemptTimeout), None)

  def until(deadline: RetryDeadline): S3Ops =
    new AwsS3Ops(client, readClient, bucket, attemptTimeout, Some(deadline))

  private def send[A](isConditional: Boolean, bodyBytes: Long)(
      call: AwsRequestOverrideConfiguration => A
  ): IO[Either[S3Failure, A]] =
    IO.blocking(limits(bodyBytes).map(call))
      .attempt
      .map(_.left.map(S3Failure.of(_, isConditional)).flatten)

  // RetryDeadline comes from IO.monotonic, which reads System.nanoTime.
  private def limits(bodyBytes: Long): Either[S3Failure, AwsRequestOverrideConfiguration] =
    deadline
      .traverse(_.usableTimeAt(System.nanoTime().nanos).toRight(S3Failure.DeadlinePassed))
      .map { timeLeft =>
        val attemptBound = attemptTimeout.map(_ + AwsS3Ops.uploadTime(bodyBytes))
        val builder = AwsRequestOverrideConfiguration.builder()
        (attemptBound.toList ++ timeLeft).minOption
          .foreach(timeout => builder.apiCallAttemptTimeout(timeout.toJava): Unit)
        timeLeft.foreach(timeout => builder.apiCallTimeout(timeout.toJava): Unit)
        builder.build()
      }

  def put(key: String, bytes: Array[Byte], pre: Precondition): IO[Either[S3Failure, String]] =
    // Copying the body must not consume time reserved for the SDK call.
    IO(RequestBody.fromBytes(bytes)).flatMap { body =>
      send(isConditional = pre != Precondition.Always, bodyBytes = bytes.length.toLong) { limits =>
        val request =
          PutObjectRequest.builder().bucket(bucket).key(key).overrideConfiguration(limits)
        pre match
          case Precondition.Always => ()
          case Precondition.IfAbsent => request.ifNoneMatch("*"): Unit
          case Precondition.IfMatch(etag) => request.ifMatch(etag): Unit
        client.putObject(request.build(), body).eTag()
      }
    }

  def get(key: String): IO[Either[S3Failure, Option[(Array[Byte], String)]]] =
    send(isConditional = false, bodyBytes = 0L) { limits =>
      val request = GetObjectRequest.builder().bucket(bucket).key(key).overrideConfiguration(limits)
      try
        val response = readClient.getObjectAsBytes(request.build())
        Some((response.asByteArray(), response.response().eTag()))
      catch
        case _: NoSuchKeyException => None
        case missing: S3Exception if missing.statusCode() == 404 => None
    }

  def list(prefix: String): IO[List[String]] =
    IO.blocking {
      val out = List.newBuilder[String]
      var token: String = null
      var more = true
      while more do
        val rb = ListObjectsV2Request.builder().bucket(bucket).prefix(prefix)
        if token != null then rb.continuationToken(token): Unit
        val resp = client.listObjectsV2(rb.build())
        resp.contents().asScala.foreach(o => out += o.key())
        if resp.isTruncated then token = resp.nextContinuationToken()
        else more = false
      out.result()
    }

  def deleteAll(keys: List[String]): IO[Unit] =
    IO.blocking {
      keys.grouped(1000).foreach { batch =>
        val objs = batch.map(kk => ObjectIdentifier.builder().key(kk).build()).asJava
        client.deleteObjects(
          DeleteObjectsRequest
            .builder()
            .bucket(bucket)
            .delete(Delete.builder().objects(objs).build())
            .build()
        ): Unit
      }
    }

  def location: IO[Either[S3Failure, BucketLocation]] =
    send(isConditional = false, bodyBytes = 0L) { limits =>
      val request = GetBucketLocationRequest.builder().bucket(bucket).overrideConfiguration(limits)
      val constraint = client.getBucketLocation(request.build()).locationConstraintAsString()
      BucketLocation.parse(Option(constraint).getOrElse(""))
    }

object AwsS3Ops:
  private[marcel] val BaseAttemptTimeout: FiniteDuration = 5.seconds

  private[marcel] val AssumedUploadBytesPerSecond: Long = 1_000_000L

  private def uploadTime(bodyBytes: Long): FiniteDuration =
    (bodyBytes * 1000L / AssumedUploadBytesPerSecond).millis
