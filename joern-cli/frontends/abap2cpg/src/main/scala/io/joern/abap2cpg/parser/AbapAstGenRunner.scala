package io.joern.abap2cpg.parser

import io.joern.abap2cpg.Config
import io.joern.x2cpg.astgen.AstGenRunner
import io.joern.x2cpg.astgen.AstGenRunner.AstGenProgramMetaData
import io.joern.x2cpg.report.ProblemSink
import io.shiftleft.semanticcpg.utils.ExternalCommand
import org.slf4j.LoggerFactory

import java.nio.file.Path
import scala.util.Try

object AbapAstGenRunner {
  private val logger = LoggerFactory.getLogger(getClass)

  private object astGenMetaData extends AstGenProgramMetaData(name = "abapgen", configPrefix = "abap2cpg")
}

class AbapAstGenRunner(config: Config, problemSink: ProblemSink = ProblemSink.LogOnly)
    extends AstGenRunner(AbapAstGenRunner.astGenMetaData, config, problemSink) {
  import AbapAstGenRunner.*

  // abapgen binaries use the standard naming from AstGenRunner base class:
  // abapgen-linux, abapgen-linux-arm, abapgen-macos, abapgen-macos-arm, abapgen-win.exe, abapgen-win-arm.exe

  // abapgen never scans hidden folders (e.g., `.cache`) and applies `--exclude-regex`
  // abapgen has no --version flag, so always use the bundled binary
  override def hasCompatibleAstGenVersion(compatibleVersion: String, path: Option[String]): Boolean = false

  override def skippedFiles(in: Path, astGenOut: List[String]): List[String] = {
    astGenOut.collect {
      case line if line.startsWith("ERR ") =>
        val filename = line.stripPrefix("ERR ").takeWhile(_ != ':')
        reportParseProblem(logger, filename, "Failed to parse")
        Some(filename)
      case line =>
        logger.debug(s"\t+ $line")
        None
    }.flatten
  }

  override protected def runAstGenNative(in: String, out: Path, exclude: String, include: String): Try[Seq[String]] = {
    val excludeCommand = if (exclude.isEmpty) Seq.empty else Seq("--exclude-regex", exclude)
    ExternalCommand.run((astGenCommand +: excludeCommand) ++ Seq(in, out.toString)).toTry
  }
}
