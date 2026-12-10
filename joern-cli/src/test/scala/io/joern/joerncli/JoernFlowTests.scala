package io.joern.joerncli

import org.scalatest.OptionValues
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

class JoernFlowTests extends AnyWordSpec with Matchers with OptionValues {

  "joern-flow argument parsing" should {
    "keep the source and destination parameter separate" in {
      val srcOnly = JoernFlow.parseConfig(Array("source", "sink", "--src-param", "1")).value
      srcOnly.srcParam shouldBe Some(1)
      srcOnly.dstParam shouldBe None

      val dstOnly = JoernFlow.parseConfig(Array("source", "sink", "--dst-param", "2")).value
      dstOnly.srcParam shouldBe None
      dstOnly.dstParam shouldBe Some(2)
    }
  }
}
