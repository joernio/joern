package io.joern.x2cpg.utils

import io.joern.x2cpg.{X2Cpg, X2CpgConfig}
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import scopt.OEffect.{DisplayToOut, Terminate}
import scopt.OParser

import scala.collection.mutable.ListBuffer

object JoernVersionTests {

  final case class StubConfig(override val genericConfig: X2CpgConfig.GenericConfig = X2CpgConfig.GenericConfig())
      extends X2CpgConfig[StubConfig] {
    override def withGenericConfig(value: X2CpgConfig.GenericConfig): StubConfig = copy(genericConfig = value)
  }

  /** A [[JoernOptionParser]] that records what it prints instead of printing it and exiting the JVM. */
  final class RecordingParser extends JoernOptionParser[Unit]("recording", "The description of the tool") {
    val out: ListBuffer[String]                 = ListBuffer.empty
    var exitState: Option[Either[String, Unit]] = None

    opt[Unit]("flag").text("some flag")

    override def displayToOut(msg: String): Unit                  = out += msg
    override def terminate(exitState: Either[String, Unit]): Unit = this.exitState = Some(exitState)
  }
}

class JoernVersionTests extends AnyWordSpec with Matchers {
  import JoernVersionTests.*

  "JoernVersion" should {

    "fall back to a readable text if there is no packaged version" in {
      JoernVersion.implementationVersion match {
        case Some(version) => JoernVersion.version shouldBe version
        case None          => JoernVersion.version shouldBe "unknown (local build)"
      }
      JoernVersion.banner shouldBe s"joern ${JoernVersion.version}"
    }
  }

  "The --version option of the frontend command line parser" should {

    "print only the version and exit successfully, without requiring the input directory" in {
      val parser       = X2Cpg.commandLineParser(OParser.builder[StubConfig].programName("stub"))
      val (_, effects) = OParser.runParser(parser, Array("--version"), StubConfig())

      // `runParser` only records the termination and keeps parsing, whereas the real parser exits right away.
      effects.take(2) shouldBe List(DisplayToOut(JoernVersion.banner), Terminate(Right(())))
    }

    "be listed in the help text" in {
      val parser = X2Cpg.commandLineParser(OParser.builder[StubConfig].programName("stub"))
      OParser.usage(parser) should include("--version")
    }
  }

  "A JoernOptionParser" should {

    "print only the version for --version, and not the description of the tool" in {
      val parser = new RecordingParser
      parser.parse(Array("--version"), ())

      parser.out.toList shouldBe List(JoernVersion.banner)
      parser.exitState shouldBe Some(Right(()))
    }

    "show the version as header of the help text, followed by the description of the tool" in {
      val parser = new RecordingParser
      parser.usage should startWith(JoernVersion.banner)
      parser.usage.indexOf("The description of the tool") should (be >= 0 and be < parser.usage.indexOf("--version"))
    }

    "not change the parsing of other options" in {
      val parser = new RecordingParser
      parser.parse(Array("--flag"), ()) shouldBe Some(())
      parser.out shouldBe empty
      parser.exitState shouldBe None
    }
  }

}
