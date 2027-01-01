package marcel.test

import marcel.runtime.store.BucketLocation

final class BucketLocationSpec extends munit.FunSuite:
  test("only a Global or dual-region bucket is not strongly consistent everywhere"):
    assertEquals(BucketLocation.parse("global"), BucketLocation.Global)
    assertEquals(BucketLocation.parse("iad,sjc"), BucketLocation.DualRegion("iad,sjc"))
    List("", "iad", "usa", "eur", "EU", "us-west-2").foreach(constraint =>
      assertEquals(BucketLocation.parse(constraint), BucketLocation.StronglyConsistent)
    )
