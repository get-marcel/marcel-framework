package marcel.test

import marcel.runtime.Promotion
import marcel.runtime.publication.IndexRequirement
import marcel.server.{MarcelServer, StartupCacheApp, StartupCacheClient}
import marcel.sync.AuthorizedUpdate
import marcel.values.MoneyCents

import cats.effect.IO
import com.comcast.ip4s.{host, port}
import fs2.io.file.Files
import io.circe.Json
import munit.CatsEffectSuite

class StartupCacheAppSpec extends CatsEffectSuite:

  test("the training app answers every request that the trainer sends"):
    Files[IO].tempDirectory.use { directory =>
      MarcelServer
        .run(
          StartupCacheApp.options((directory / "app.db").toNioPath),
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
            _ <- client.createOrders(2)
            orders <- client.listOrders.map(_.map(_.id))
            answers <- client.useOrder(orders.head, quantity = 5)
          yield
            val changed = answers.change match
              case AuthorizedUpdate.Delta(delta) => delta.patch.upserts.values.toList
              case snapshot => fail(s"expected a delta, got $snapshot")
            assertEquals(
              changed.map(_.view.mapValues(_.get("quantity")).toMap),
              List(Map(orders.head.toRef -> Some(Json.fromInt(5))))
            )
            assertEquals(
              answers.found.map(order => (order.id, order.quantity)),
              Some((orders.head, 5))
            )
            assertEquals(
              answers.listed.map(order => order.id -> order.quantity).toMap,
              Map(orders.head -> 5, orders.last -> 1)
            )
            assertEquals(
              answers.quote,
              StartupCacheApp.TrainingQuote(
                lines = List.range(1, 11).map(quantity => MoneyCents.unsafe(quantity * 250L)),
                total = MoneyCents.unsafe(13750)
              )
            )
        }
    }
