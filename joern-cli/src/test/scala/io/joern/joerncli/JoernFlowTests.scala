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
    val flowConfig = FlowConfig(cpgFileName, srcRegex = "source", dstRegex = "sink")

    "apply the missing overlays and find the flow in a CPG as written by a frontend" in {
      val stdout = new ByteArrayOutputStream()

      Console.withOut(new PrintStream(stdout, true, StandardCharsets.UTF_8)) {
        JoernFlow.run(flowConfig)
      }

      stdout.toString(StandardCharsets.UTF_8) should (include("input") and include("sink"))
    }

    "write the flows to the file given via `--out`" in {
      val tempDir = os.temp.dir(prefix = "joern-flow-test")
      val outFile = tempDir / "nested" / "flows.txt"
      val stdout  = new ByteArrayOutputStream()

      Console.withOut(new PrintStream(stdout, true, StandardCharsets.UTF_8)) {
        JoernFlow.run(flowConfig.copy(outFile = Some(outFile.toString)))
      }

      stdout.toString(StandardCharsets.UTF_8) shouldBe empty
      os.read(outFile) should include("input")
    }

    "write the flows to stdout if `--out` is not given" in {
      val stdout = new ByteArrayOutputStream()

      Console.withOut(new PrintStream(stdout, true, StandardCharsets.UTF_8)) {
        JoernFlow.run(flowConfig)
      }

      stdout.toString(StandardCharsets.UTF_8) should include("input")
    }

    "refuse to overwrite an existing output file" in {
      val tempDir = os.temp.dir(prefix = "joern-flow-test")
      val outFile = tempDir / "flows.txt"
      os.write(outFile, "do not touch")

      JoernFlow.validate(flowConfig.copy(outFile = Some(outFile.toString))).isLeft shouldBe true
      os.read(outFile) shouldBe "do not touch"
    }

    "reject a missing input CPG" in {
      val missing = (os.temp.dir(prefix = "joern-flow-test") / "missing.bin").toString

      JoernFlow.validate(flowConfig.copy(cpgFileName = missing)).isLeft shouldBe true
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

    "accept the output file" in {
      JoernFlow.parseConfig(Array("source", "sink", "-o", "flows.txt")).value.outFile shouldBe Some("flows.txt")
      JoernFlow.parseConfig(Array("source", "sink", "--out", "flows.txt")).value.outFile shouldBe Some("flows.txt")
      JoernFlow.parseConfig(Array("source", "sink")).value.outFile shouldBe None
    }
  }
}
