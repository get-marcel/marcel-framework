package marcel.test

import marcel.runtime.store.BucketLocation

final class BucketLocationSpec extends munit.FunSuite:
  test("only a Global or dual-region bucket is not strongly consistent across regions"):
    List("global", "iad,sjc").foreach(constraint =>
      assertEquals(
        BucketLocation.parse(constraint),
        BucketLocation.EventuallyConsistentAcrossRegions(constraint)
      )
    )
    List("", "iad", "usa", "eur", "EU", "us-west-2", "auto").foreach(constraint =>
      assertEquals(BucketLocation.parse(constraint), BucketLocation.StronglyConsistent)
    )
