package marcel.test
import com.sun.net.httpserver.HttpServer
import io.circe.syntax.*
import marcel.codec.Codecs.given
import marcel.core.*
import marcel.runtime.store.HeadBody
import software.amazon.awssdk.auth.credentials.*
import software.amazon.awssdk.core.sync.RequestBody
import software.amazon.awssdk.http.urlconnection.UrlConnectionHttpClient
import software.amazon.awssdk.regions.Region
import software.amazon.awssdk.services.s3.S3Client
import java.lang.management.ManagementFactory
import java.net.{InetSocketAddress, URI}
import java.time.Instant

class HeadCpuSpec extends munit.FunSuite:
  override val munitTimeout = scala.concurrent.duration.Duration(5, "min")
  test("cpu"):
    val server = HttpServer.create(InetSocketAddress("127.0.0.1", 0), 0)
    val _ = server.createContext(
      "/",
      exchange =>
        val _ = exchange.getRequestBody.readAllBytes()
        exchange.getResponseHeaders.add("ETag", "\"e\"")
        exchange.sendResponseHeaders(200, -1)
        exchange.close()
    )
    server.start()
    val client = S3Client
      .builder()
      .httpClientBuilder(UrlConnectionHttpClient.builder())
      .credentialsProvider(StaticCredentialsProvider.create(AwsBasicCredentials.create("a", "b")))
      .region(Region.US_EAST_1)
      .forcePathStyle(true)
      .endpointOverride(URI.create(s"http://127.0.0.1:${server.getAddress.getPort}"))
      .build()
    val event: Event = Event.CommandInvoked(
      EventEnvelope(EventId("e" * 36), Instant.EPOCH, TxnId("t" * 36)),
      CommandName("X"),
      Map("text" -> ("x" * 420).asJson),
      None,
      ClientReqId("r" * 36)
    )
    val size = event.asJson.noSpaces.length
    val threads = ManagementFactory.getThreadMXBean
    def put(key: String, bytes: Array[Byte]) =
      val _ = client.putObject(
        b =>
          val _ = b.bucket("b").key(key).ifNoneMatch("*")
        ,
        RequestBody.fromBytes(bytes)
      )
    def cpu(name: String, times: Int)(run: => Unit): Unit =
      val start = threads.getCurrentThreadCpuTime
      (1 to times).foreach(_ => run)
      println(
        f"CPU $name%-28s ${(threads.getCurrentThreadCpuTime - start) / 1e6 / times}%.3f ms (event $size bytes)"
      )
    (1 to 3).foreach { _ =>
      cpu("two PUTs", 1500) {
        put("seg", event.asJson.noSpaces.getBytes("UTF-8"));
        put("HEAD", HeadBody(1, 1).asJson.noSpaces.getBytes("UTF-8"))
      }
      List(1, 16, 32, 64).foreach { n =>
        cpu(s"one PUT, $n events", 1500)(
          put("HEAD", HeadBody(1, 100, List.fill(n)(event)).asJson.noSpaces.getBytes("UTF-8"))
        )
      }
    }
    server.stop(0)
