package marcel.test

import marcel.boot.{AppSecretsBase, Secret, Secrets}
import munit.FunSuite

class AppSecretsBaseSpec extends FunSuite:

  test("all: collects every Secret val in declaration order") {
    object Sample extends AppSecretsBase:
      val openAi = Secret("OPENAI_API_KEY", "OpenAI key")
      val stripe = Secret("STRIPE_SECRET_KEY", "Stripe key")
      val webhook = Secret("WEBHOOK_TOKEN", "Webhook token")

    assertEquals(
      Sample.all.map(_.name),
      List("OPENAI_API_KEY", "STRIPE_SECRET_KEY", "WEBHOOK_TOKEN")
    )
  }

  test("all: ignores non-Secret vals and methods") {
    object Mixed extends AppSecretsBase:
      val a = Secret("A", "")
      val notASecret = "just a string"
      val b = Secret("B", "")
      def helper(): Int = 42

    assertEquals(Mixed.all.map(_.name), List("A", "B"))
  }

  test("all: empty when implementor declares nothing") {
    object Empty extends AppSecretsBase
    assertEquals(Empty.all, Nil)
  }

  test("migration verification supplies placeholders without leaking into normal initialization") {
    Secrets.initForMigrationVerification(Map("REAL" -> "bound-value"))
    assertEquals(Secrets.get("REAL"), Some("bound-value"))
    assertEquals(
      Secrets.get("SEED_PASSWORD"),
      Some("marcel-migration-verifier-placeholder:SEED_PASSWORD")
    )

    Secrets.init(Map.empty)
    assertEquals(Secrets.get("SEED_PASSWORD"), None)
  }
