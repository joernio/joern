package io.joern.c2cpg

import io.joern.c2cpg.parser.FileDefaults
import io.joern.c2cpg.passes.*
import io.joern.x2cpg.X2Cpg.withNewEmptyCpg
import io.joern.x2cpg.{SourceFiles, X2CpgFrontend}
import io.joern.x2cpg.passes.frontend.{MetaDataPass, TypeNodePass}
import io.joern.x2cpg.report.ScanReport
import io.shiftleft.codepropertygraph.generated.{Cpg, Languages}
import org.slf4j.LoggerFactory

import java.util.regex.Pattern
import scala.util.Try
import scala.util.control.NonFatal
import scala.util.matching.Regex

class C2Cpg extends X2CpgFrontend {
  final override type ConfigType = Config
  override val defaultConfig = Config()

  private val logger = LoggerFactory.getLogger(classOf[C2Cpg])

  def createCpg(config: Config): Try[Cpg] = createCpg(config, new ScanReport())

  override def createCpg(config: Config, report: ScanReport): Try[Cpg] = {
    withNewEmptyCpg(config.outputPath, config) { (cpg, config) =>
      new MetaDataPass(cpg, Languages.NEWC, config.inputPath).createAndApply()

      val preprocessedFiles    = allPreprocessedFiles(config)
      val srcFileExtensions    = gatherFileExtensions(config)
      val headerFileExtensions = Set(FileDefaults.CHeaderFileExtension)

      val sourcePass = new AstCreationPass(cpg, preprocessedFiles, srcFileExtensions, config, report = report)
      sourcePass.createAndApply()

      val headerPass = new AstCreationPass(
        cpg,
        preprocessedFiles,
        headerFileExtensions,
        config,
        previousAccumulator = Some(sourcePass.accumulatedState()),
        report = report
      )
      headerPass.createAndApply()

      TypeNodePass.withRegisteredTypes(headerPass.typesSeen(), cpg).createAndApply()
      new TypeDeclNodePass(cpg, config).createAndApply()
      new FunctionDeclNodePass(cpg, headerPass.unhandledMethodDeclarations(), config).createAndApply()
      new OverriddenMethodsPass(cpg, headerPass.accumulatedState()).createAndApply()
      new FullNameUniquenessPass(cpg).createAndApply()
    }
  }

  private def gatherFileExtensions(config: Config): Set[String] = {
    FileDefaults.SourceFileExtensions ++
      FileDefaults.CppHeaderFileExtensions ++
      Option.when(config.withPreprocessedFiles)(FileDefaults.PreprocessedExt).toList
  }

  private def allPreprocessedFiles(config: Config): List[String] = {
    if (config.withPreprocessedFiles) {
      SourceFiles
        .determine(
          config.inputPath,
          Set(FileDefaults.PreprocessedExt),
          ignoredDefaultRegex = Option(C2Cpg.DefaultIgnoredFolders),
          ignoredFilesRegex = Option(config.ignoredFilesRegex),
          ignoredFilesPath = Option(config.ignoredFiles)
        )
    } else { List.empty }
  }

  def printIfDefsOnly(config: Config): Unit = {
    try {
      new PreprocessorPass(config).run().foreach(stmt => print(s"$stmt,"))
    } catch {
      case NonFatal(ex) =>
        logger.error("Failed to print preprocessor statements.", ex)
        throw ex
    }
  }

}

object C2Cpg {

  private val EscapedFileSeparator = Pattern.quote(java.io.File.separator)

  val DefaultIgnoredFolders: List[Regex] = List(
    s"(.*[$EscapedFileSeparator])?\\..*".r,
    s"(.*[$EscapedFileSeparator])?tests?[$EscapedFileSeparator].*".r,
    s"(.*[$EscapedFileSeparator])?CMakeFiles[$EscapedFileSeparator].*".r
  )

}
