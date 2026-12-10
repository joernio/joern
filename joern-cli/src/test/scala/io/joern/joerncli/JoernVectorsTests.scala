package io.joern.joerncli

import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.io.{ByteArrayOutputStream, PrintStream}
import java.nio.charset.StandardCharsets
import java.nio.file.Paths

class JoernVectorsTests extends AnyWordSpec with Matchers with AbstractJoernCliTest {

  private def assertVectorJson(json: String): Unit = {
    val parsed = ujson.read(json).obj
    parsed.keySet should contain allOf ("objects", "vectors", "edges")
    parsed("objects").arr should not be empty
    parsed("vectors").arr.size shouldBe parsed("objects").arr.size
    parsed("edges").arr should not be empty
  }

  "joern-vectors for example code 'testcode/free'" should withTestCpg(
    Paths.get(getClass.getClassLoader.getResource("testcode/free").toURI)
  ) { case (_, cpgFileName) =>
    "write valid JSON to the file given via `--out`" in {
      val tempDir = os.temp.dir(prefix = "joern-vectors-test")
      val outFile = tempDir / "nested" / "vectors.json"
      val stdout  = new ByteArrayOutputStream()

      Console.withOut(new PrintStream(stdout, true, StandardCharsets.UTF_8)) {
        JoernVectors.run(JoernVectors.Config(cpgFileName, outFile = Some(outFile.toString)))
      }

      stdout.toString(StandardCharsets.UTF_8) shouldBe empty
      assertVectorJson(os.read(outFile))
    }

    "write valid JSON to stdout if `--out` is not given" in {
      val stdout = new ByteArrayOutputStream()

      Console.withOut(new PrintStream(stdout, true, StandardCharsets.UTF_8)) {
        JoernVectors.run(JoernVectors.Config(cpgFileName))
      }

      assertVectorJson(stdout.toString(StandardCharsets.UTF_8))
    }

    "include the feature map in the output if requested" in {
      val tempDir = os.temp.dir(prefix = "joern-vectors-test")
      val outFile = tempDir / "vectors.json"

      JoernVectors.run(JoernVectors.Config(cpgFileName, outFile = Some(outFile.toString), dimToFeature = true))

      ujson.read(os.read(outFile)).obj.keySet should contain("dimToFeature")
    }

    "refuse to overwrite an existing output file" in {
      val tempDir = os.temp.dir(prefix = "joern-vectors-test")
      val outFile = tempDir / "vectors.json"
      os.write(outFile, "do not touch")

      val config = JoernVectors.Config(cpgFileName, outFile = Some(outFile.toString))

      JoernVectors.validate(config).isLeft shouldBe true
      os.read(outFile) shouldBe "do not touch"
    }

    "reject a missing input CPG" in {
      val config = JoernVectors.Config((os.temp.dir(prefix = "joern-vectors-test") / "missing.bin").toString)

      JoernVectors.validate(config).isLeft shouldBe true
    }
  }
}
