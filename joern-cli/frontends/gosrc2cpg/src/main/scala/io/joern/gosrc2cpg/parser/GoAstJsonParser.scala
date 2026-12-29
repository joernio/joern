package io.joern.gosrc2cpg.parser

import io.joern.gosrc2cpg.model.GoMod
import io.joern.x2cpg.astgen.ParserResult
import io.shiftleft.semanticcpg.utils.FileUtil.*
import io.shiftleft.utils.IOUtils
import org.slf4j.LoggerFactory
import ujson.Value.Value
import upickle.default.*

import java.nio.file.Path
import scala.util.{Try, Success, Failure}

object GoAstJsonParser {

  private val logger = LoggerFactory.getLogger(getClass)

  /** Reads the goastgen JSON output of `sourceFile`. The `node_filename` stored in the JSON is deliberately ignored: it
    * honours `//line` directives (e.g. in quicktemplate `.qtpl.go` files) and then does not point to `sourceFile`.
    */
  def readFile(file: Path, sourceFile: Path): ParserResult = {
    val jsonContent       = IOUtils.readLinesInFile(file).mkString
    val json              = ujson.read(jsonContent)
    val sourceFileContent = IOUtils.readEntireFile(sourceFile)
    ParserResult(sourceFile.fileName, sourceFile.toString, json, sourceFileContent)
  }

  def readModFile(file: Path): Option[GoMod] = {
    val jsonContent = IOUtils.readLinesInFile(file).mkString
    Try(read[GoMod](jsonContent)) match {
      case Failure(error) =>
        logger.warn(s"Error decoding JSON - '${file.toString}'", error)
        None
      case Success(x) => Some(x)
    }
  }
}
