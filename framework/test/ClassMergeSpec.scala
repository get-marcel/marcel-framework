package marcel.views

import io.circe.Decoder
import io.circe.parser.decode
import munit.FunSuite

import java.nio.charset.StandardCharsets.UTF_8
import scala.util.Using

class ClassMergeSpec extends FunSuite:
  private case class Sample(classes: String, merged: String) derives Decoder

  test("the server keeps the classes that tailwind-merge keeps in the browser"):
    val samples = Using.resource(getClass.getResourceAsStream("/class-merge-samples.json"))(in =>
      decode[List[Sample]](String(in.readAllBytes(), UTF_8)).fold(throw _, identity)
    )
    assert(samples.sizeIs > 200, samples.size)
    val differing = samples
      .map(sample => sample -> ClassMerge.framework(sample.classes))
      .collect { case (sample, merged) if merged != sample.merged => (sample, merged) }
    assertEquals(differing.take(5), Nil)

  test("only separators leave no class"):
    assertEquals(List("", "  \n ").map(ClassMerge.framework), List("", ""))
