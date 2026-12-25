package io.joern.javasrc2cpg.util

import com.github.javaparser.{JavaParser, ParserConfiguration}
import com.github.javaparser.ParserConfiguration.LanguageLevel
import com.github.javaparser.ast.CompilationUnit
import com.github.javaparser.ast.Node.{NODE_BY_BEGIN_POSITION, Parsedness}
import io.joern.javasrc2cpg.util.Delombok.DelombokMode
import io.joern.javasrc2cpg.util.SourceParser.fileIfExists
import io.joern.javasrc2cpg.{Config, JavaSrc2Cpg}
import io.joern.x2cpg.SourceFiles
import io.joern.x2cpg.report.{Category, ProblemSink}
import io.shiftleft.semanticcpg.utils.FileUtil.*
import io.shiftleft.semanticcpg.utils.FileUtil
import io.shiftleft.utils.IOUtils
import org.slf4j.LoggerFactory

import java.nio.charset.{Charset, StandardCharsets}
import java.nio.file.{Files, Path, Paths}
import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.RichOptional
import scala.util.Try
import scala.util.matching.Regex

class SourceParser(
  val relativeFilenames: List[String],
  analysisRoot: Path,
  typesRoot: Path,
  dirToDelete: Option[Path],
  inputPath: Path,
  sourceMapsByRelativePath: Map[String, DelombokSourceMap],
  analysisUsesDelombokedRoot: Boolean,
  problems: ProblemSink = ProblemSink.LogOnly
) {

  private val logger = LoggerFactory.getLogger(this.getClass)

  def sourceMap(relativeFilename: String): DelombokSourceMap =
    sourceMapsByRelativePath.getOrElse(relativeFilename, DelombokSourceMap.Identity)

  /** Parse the given file into a JavaParser CompliationUnit that will be used for creating the CPG AST.
    *
    * @param relativeFilename
    *   path to the input file relative to the project root.
    * @param saveFileContent
    *   if true, the raw text for the file is returned as the second item in the tuple.
    */
  def parseAnalysisFile(
    relativeFilename: String,
    saveFileContent: Boolean
  ): Option[(CompilationUnit, Option[String])] = {
    val analysisFilename = analysisRoot.resolve(relativeFilename).toString
    // Need to store tokens for position information.
    fileIfExists(analysisFilename).flatMap { file =>
      val compilationUnit = parse(file, storeTokens = true, problems, Some(relativeFilename))
      val contentPath     = if (analysisUsesDelombokedRoot) inputPath.resolve(relativeFilename) else file
      val fileContent     = Option
        .when(saveFileContent) {
          Try(IOUtils.readEntireFile(contentPath))
            .orElse(Try(contentPath.fileContent(Charset.defaultCharset())))
            .orElse(Try(contentPath.fileContent(StandardCharsets.ISO_8859_1)))
            .toOption
            .map(_.replaceAll("\r\n", "\n"))
        }
        .flatten

      compilationUnit.map(cu => (cu, fileContent))
    }
  }

  /** Parse the given file into a JavaParser CompliationUnit that will be used for reading type information. These
    * should not be used for determining the structure of the AST.
    *
    * @param relativeFilename
    *   path to the input file relative to the project root.
    */
  def parseTypesFile(relativeFilename: String): Option[CompilationUnit] = {
    val typesFilename = typesRoot.resolve(relativeFilename).toString
    fileIfExists(typesFilename).flatMap(parse(_, storeTokens = false, ProblemSink.LogOnly, None))
  }

  /** @param sink
    *   receives the problems of the file. The files that are only parsed to read type information are not reported.
    * @param relativeFilename
    *   the file as reported, if it is reported.
    */
  private def parse(
    file: Path,
    storeTokens: Boolean,
    sink: ProblemSink,
    relativeFilename: Option[String]
  ): Option[CompilationUnit] = {
    val javaParserConfig =
      new ParserConfiguration()
        .setLanguageLevel(LanguageLevel.JAVA_25)
        .setStoreTokens(storeTokens)
    val parseResult = new JavaParser(javaParserConfig).parse(file)

    parseResult.getProblems.asScala.toList match {
      case Nil            => // Just carry on as usual
      case parserProblems =>
        sink.warn(
          Category.FileParse,
          s"Encountered problems while parsing: ${parserProblems.map(_.getMessage).mkString("; ")}",
          Some(relativeFilename.getOrElse(file.fileName)),
          logger = logger
        )
    }

    parseResult.getResult.toScala match {
      case Some(result) if result.getParsed == Parsedness.PARSED => Some(result)
      case _                                                     =>
        logger.warn(s"Failed to process '${file.fileName}'")
        None
    }
  }

  def cleanupDelombokOutput(): Unit = {
    dirToDelete.foreach(FileUtil.delete(_))
  }

}

object SourceParser {
  case class FileInfo(relativePath: Path, packageName: Option[String], usesLombok: Boolean)

  object FileInfo {

    private val PackageNameRegex: Regex = raw"package\s+([a-zA-Z$$_.]+)\s*;".r

    def getFileInfo(inputDir: Path, filename: String): Option[FileInfo] = {
      fileIfExists(filename).map { file =>
        val relativePath = inputDir.relativize(Path.of(filename))
        val content      = file.fileContent

        val packageName = PackageNameRegex.findFirstMatchIn(content).map(_.group(1))

        val usesLombok = content.contains("lombok")

        new FileInfo(relativePath, packageName, usesLombok)
      }
    }
  }

  private val logger = LoggerFactory.getLogger(this.getClass)

  private def checkExists(file: Path): Option[Path] = {
    if (Files.exists(file)) {
      Option(file)
    } else {
      logger.warn(s"Attempting to open file, but it does not exist: ${file.toString}")
      None
    }
  }
  private[util] def fileIfExists(path: Path): Option[Path] = {
    checkExists(path)
  }

  private[util] def fileIfExists(filename: String): Option[Path] = {
    val file = Paths.get(filename)
    checkExists(file)
  }

  def apply(
    config: Config,
    filenamesOverride: Option[List[String]],
    dependencies: List[String] = Nil,
    problems: ProblemSink = ProblemSink.LogOnly
  ): SourceParser = {
    val inputPath = Path.of(config.inputPath)

    val fileInfo = filenamesOverride
      .getOrElse(
        SourceFiles.determine(
          config.inputPath,
          JavaSrc2Cpg.sourceFileExtensions,
          ignoredDefaultRegex = Option(config.defaultIgnoredFilesRegex),
          ignoredFilesRegex = Option(config.ignoredFilesRegex),
          ignoredFilesPath = Option(config.ignoredFiles)
        )
      )
      .flatMap(FileInfo.getFileInfo(inputPath, _))

    val usesLombok = fileInfo.exists(_.usesLombok)

    var dirToDelete: Option[Path] = None
    lazy val delombokResult       = Delombok.run(inputPath, fileInfo, config.delombokJavaHome, dependencies, problems)
    lazy val delombokDir          = {
      dirToDelete = Option.when(delombokResult.isDelombokedPath)(delombokResult.path)
      delombokResult.path
    }

    val (analysisRoot, typesRoot) = Delombok.parseDelombokModeOption(config.delombokMode) match {
      case DelombokMode.Default if usesLombok =>
        logger.info(s"Analysing delomboked code as lombok dependency was found.")
        (delombokDir, delombokDir)

      case DelombokMode.Default => (inputPath, inputPath)

      case DelombokMode.NoDelombok => (inputPath, inputPath)

      case DelombokMode.TypesOnly => (inputPath, delombokDir)

      case DelombokMode.RunDelombok => (delombokDir, delombokDir)
    }

    val sourceMapsByRelativePath =
      if (analysisRoot != inputPath) {
        fileInfo.flatMap { file =>
          val relativePath   = file.relativePath.toString
          val originalPath   = inputPath.resolve(file.relativePath)
          val delombokedPath = analysisRoot.resolve(file.relativePath)
          if (!Files.exists(originalPath) || !Files.exists(delombokedPath)) {
            None
          } else if (java.util.Arrays.equals(Files.readAllBytes(originalPath), Files.readAllBytes(delombokedPath))) {
            None
          } else {
            val originalContent   = IOUtils.readEntireFile(originalPath)
            val delombokedContent = IOUtils.readEntireFile(delombokedPath)
            DelombokSourceMap.build(originalContent, delombokedContent) match {
              case Some(sourceMap) => Some(relativePath -> sourceMap)
              case None            =>
                logger.warn(s"Could not align delomboked positions for '$relativePath'; using delomboked line numbers.")
                None
            }
          }
        }.toMap
      } else {
        Map.empty[String, DelombokSourceMap]
      }

    new SourceParser(
      fileInfo.map(_.relativePath.toString),
      analysisRoot,
      typesRoot,
      dirToDelete,
      inputPath,
      sourceMapsByRelativePath,
      analysisUsesDelombokedRoot = analysisRoot != inputPath,
      problems
    )
  }
}
