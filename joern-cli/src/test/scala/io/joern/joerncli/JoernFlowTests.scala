package io.joern.joerncli

import org.scalatest.OptionValues
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.io.{ByteArrayOutputStream, PrintStream}
import java.nio.charset.StandardCharsets
import java.nio.file.Paths

class JoernFlowTests extends AnyWordSpec with Matchers with OptionValues with AbstractJoernCliTest {

  "joern-flow for example code 'testcode/flow'" should withTestCpg(
    Paths.get(getClass.getClassLoader.getResource("testcode/flow").toURI)
  ) { case (_, cpgFileName) =>
    "apply the missing overlays and find the flow in a CPG as written by a frontend" in {
      val stdout = new ByteArrayOutputStream()

      Console.withOut(new PrintStream(stdout, true, StandardCharsets.UTF_8)) {
        JoernFlow.run(FlowConfig(cpgFileName, srcRegex = "source", dstRegex = "sink"))
      }

      stdout.toString(StandardCharsets.UTF_8) should (include("input") and include("sink"))
    }
  }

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
