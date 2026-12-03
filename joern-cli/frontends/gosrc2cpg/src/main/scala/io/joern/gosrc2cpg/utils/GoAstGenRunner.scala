package io.joern.gosrc2cpg.utils

import io.joern.gosrc2cpg.Config
import io.joern.x2cpg.{SourceFiles, astgen}
import io.joern.x2cpg.astgen.AstGenRunner
import io.joern.x2cpg.astgen.AstGenRunner.{AstGenProgramMetaData, AstGenRunnerResult}
import io.joern.x2cpg.report.ProblemSink
import io.joern.x2cpg.utils.Environment
import io.joern.x2cpg.utils.Environment.{ArchitectureType, OperatingSystemType}
import io.shiftleft.semanticcpg.utils.FileUtil.*
import io.shiftleft.semanticcpg.utils.{ExternalCommand, FileUtil}
import org.slf4j.LoggerFactory

import java.nio.file.{Path, Paths}
import scala.collection.mutable.ListBuffer
import scala.util.Try

object GoAstGenRunner {
  private val logger = LoggerFactory.getLogger(getClass)
  case class GoAstGenRunnerResult(
    modulePath: String = "",
    parsedModFile: Option[String] = None,
    parsedFiles: List[String] = List.empty,
    skippedFiles: List[String] = List.empty
  ) extends AstGenRunnerResult

  private object astGenMetaData extends AstGenProgramMetaData(name = "goastgen", configPrefix = "gosrc2cpg")

  /** The exclude regex for goastgen.
    *
    * goastgen ignores a regex it cannot compile altogether. This must not make it scan hidden folders, so the regex of
    * the user is dropped in this case. That is not a loss: it is ignored by goastgen anyway, and applied to the
    * generated files by Joern.
    */
  private[utils] def excludeRegexFor(userExcludeRegex: String): String = {
    val compatible =
      if (AstGenRunner.Re2IncompatibleSyntax.findFirstIn(userExcludeRegex).isDefined) "" else userExcludeRegex
    AstGenRunner.excludeRegexWithHiddenFolders(compatible)
  }
}

class GoAstGenRunner(config: Config, includeFileRegex: String = "", problemSink: ProblemSink = ProblemSink.LogOnly)
    extends AstGenRunner(GoAstGenRunner.astGenMetaData, config, problemSink) {
  import io.joern.gosrc2cpg.utils.GoAstGenRunner.*

  override val WinX86   = "windows.exe"
  override val LinuxArm = "linux-arm64"
  override val MacArm   = "macos-arm64"

  override val SupportedBinaries: Set[(OperatingSystemType, ArchitectureType)] = Set(
    Environment.OperatingSystemType.Windows -> Environment.ArchitectureType.X86,
    Environment.OperatingSystemType.Linux   -> Environment.ArchitectureType.X86,
    Environment.OperatingSystemType.Linux   -> Environment.ArchitectureType.ARMv8,
    Environment.OperatingSystemType.Mac     -> Environment.ArchitectureType.X86,
    Environment.OperatingSystemType.Mac     -> Environment.ArchitectureType.ARMv8
  )

  override def skippedFiles(in: Path, astGenOut: List[String]): List[String] = {
    val skipped = astGenOut.collect {
      case out if out.startsWith("Failed to generate AST for ") =>
        val filename = out.stripPrefix("Failed to generate AST for ").strip()
        reportParseProblem(logger, filename, "Failed to generate an AST")
        Option(filename)
      case out if !out.startsWith("Converted") =>
        val filename = out.substring(0, out.indexOf(" "))
        val reason   = out.substring(out.indexOf(" ") + 1)
        reportParseProblem(logger, (in / filename).toString, s"Failed to parse: $reason")
        Option(filename)
      case out =>
        logger.debug(s"\t+ $out")
        None
    }
    skipped.flatten
  }

  override def fileFilter(file: String, out: Path): Boolean = {
    file.stripSuffix(".json").replace(out.toString, config.inputPath) match {
      case filePath if isIgnoredByUserConfig(filePath) => false
      case filePath if filePath.endsWith(".mod")       => false
      case _                                           => true
    }
  }

  private def filterModFile(files: List[String], out: Path): List[String] = {
    files.filter { file =>
      file.stripSuffix(".json").replace(out.toString, config.inputPath) match {
        case filePath if filePath.endsWith(".mod") => true
        case _                                     => false
      }
    }
  }

  override protected def runAstGenNative(in: String, out: Path, exclude: String, include: String): Try[Seq[String]] = {
    val excludeCommand = Seq("-exclude", excludeRegexFor(exclude))
    val includeCommand = if (include.isEmpty) Seq.empty else Seq("-include-packages", include)
    ExternalCommand
      .run((astGenCommand +: excludeCommand) ++ includeCommand ++ Seq("-out", out.toString, in))
      .toTry
  }

  def executeForGo(out: Path): List[GoAstGenRunnerResult] = {
    val in = Paths.get(config.inputPath)
    logger.info(s"Running goastgen in '$config.inputPath' ...")
    val result        = runAstGen(config.inputPath, out, config.ignoredFilesRegex.toString(), includeFileRegex)
    val srcFiles      = astGenOutputFiles(out)
    val parsedModFile = filterModFile(srcFiles, out)
    val parsed        = filterFiles(srcFiles, out)
    val skipped       = skippedFiles(in, result.toList)
    segregateByModule(config.inputPath, out.toString, parsedModFile, parsed, skipped)
  }

  /** Segregate all parsed files including go.mod files under separate modules. This will also segregate modules defined
    * inside another module
    */
  private def segregateByModule(
    inputPath: String,
    outPath: String,
    parsedModFiles: List[String],
    parsedFiles: List[String],
    skippedFiles: List[String]
  ): List[GoAstGenRunnerResult] = {
    val moduleMeta: ModuleMeta =
      ModuleMeta(inputPath, outPath, None, ListBuffer[String](), ListBuffer[String](), ListBuffer[ModuleMeta]())
    if (parsedModFiles.nonEmpty) {
      parsedModFiles
        .sortBy(_.split(UtilityConstants.fileSeparateorPattern).length)
        .foreach { modFile =>
          moduleMeta.addModFile(modFile, inputPath, outPath)
        }
      parsedFiles.foreach(moduleMeta.addParsedFile)
      skippedFiles.foreach(moduleMeta.addSkippedFile)
      if (moduleMeta.parsedFiles.isEmpty) {
        moduleMeta.getOnlyChildren
      } else {
        // Files under no parsed go.mod: the input root has none, or goastgen failed to parse it. Keep them as a
        // module without a go.mod instead of dropping them.
        logger.warn(
          s"${moduleMeta.parsedFiles.size} file(s) are not under any parsed go.mod; processing them without module information"
        )
        moduleMeta.getAllChildren
      }
    } else {
      parsedFiles.foreach(moduleMeta.addParsedFile)
      skippedFiles.foreach(moduleMeta.addSkippedFile)
      moduleMeta.getAllChildren
    }
  }

  private def getParentFolder(path: String): String = {
    val parent = Paths.get(path).getParent
    if (parent != null) parent.toString else ""
  }

  case class ModuleMeta(
    modulePath: String,
    outputModulePath: String,
    modFilePath: Option[String],
    parsedFiles: ListBuffer[String],
    skippedFiles: ListBuffer[String],
    childModules: ListBuffer[ModuleMeta]
  ) {
    def addModFile(modFile: String, inputPath: String, outPath: String): Unit = {
      childModules.collectFirst {
        case childMod if modFile.startsWith(childMod.outputModulePath) =>
          childMod.addModFile(modFile, inputPath, outPath)
      } match {
        case None =>
          val outmodpath = getParentFolder(modFile)
          childModules.addOne(
            ModuleMeta(
              outmodpath.replace(outPath, inputPath),
              outmodpath,
              Some(modFile),
              ListBuffer[String](),
              ListBuffer[String](),
              ListBuffer[ModuleMeta]()
            )
          )
        case _ =>
      }
    }

    def addParsedFile(parsedFile: String): Unit = {
      childModules.collectFirst {
        case childMod if parsedFile.startsWith(childMod.outputModulePath) =>
          childMod.addParsedFile(parsedFile)
      } match {
        case None => parsedFiles.addOne(parsedFile)
        case _    =>
      }
    }

    def addSkippedFile(skippedFile: String): Unit = {
      childModules.collectFirst {
        case childMod if skippedFile.startsWith(childMod.outputModulePath) =>
          childMod.addSkippedFile(skippedFile)
      } match {
        case None => skippedFiles.addOne(skippedFile)
        case _    =>
      }
    }

    def getOnlyChildren: List[GoAstGenRunnerResult] = {
      childModules.flatMap(_.getAllChildren).toList
    }

    def getAllChildren: List[GoAstGenRunnerResult] = {
      getOnlyChildren ++ List(
        GoAstGenRunnerResult(
          modulePath = modulePath,
          parsedModFile = modFilePath,
          parsedFiles = parsedFiles.toList,
          skippedFiles = skippedFiles.toList
        )
      )
    }
  }
}
