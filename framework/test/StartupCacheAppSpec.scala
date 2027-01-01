package marcel.test

import marcel.runtime.Promotion
import marcel.runtime.publication.IndexRequirement
import marcel.server.{MarcelServer, StartupCacheApp, StartupCacheClient}

import cats.effect.IO
import com.comcast.ip4s.{host, port}
import fs2.io.file.Files
import munit.CatsEffectSuite

class StartupCacheAppSpec extends CatsEffectSuite:

  test("the training app answers every request that the trainer sends"):
    Files[IO].tempDirectory.use { directory =>
      MarcelServer
        .run(
          StartupCacheApp.App.opts.copy(dbPath = (directory / "app.db").toNioPath),
          directory,
          host"127.0.0.1",
          port"0",
          indexRequirement = IndexRequirement.PublishedOrSource,
          promotion = Promotion.AtBoot,
          viewsJar = None
        )
        .flatMap(server => StartupCacheClient.open(server.address.getPort))
        .use { client =>
          for
            _ <- client.schema
            orders <- client.createOrders(2)
            quote <- client.useOrder(orders.head)
          yield
            assertEquals(orders.distinct.size, 2)
            assertEquals(
              quote,
              StartupCacheApp.TrainingQuote(List.range(1, 11).map(_ * 250L), totalCents = 13750)
            )
        }
    }
