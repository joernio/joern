package io.joern.x2cpg.astgen

import com.typesafe.config.ConfigFactory
import io.joern.x2cpg.astgen.AstGenRunner.AstGenProgramMetaData
import io.joern.x2cpg.report.{Category, ProblemSink}
import io.joern.x2cpg.utils.Environment.{ArchitectureType, OperatingSystemType}
import io.joern.x2cpg.utils.{Environment, ExcludeRegex, JoernRunfilesLocator}
import io.joern.x2cpg.{SourceFiles, X2CpgConfig}
import io.shiftleft.semanticcpg.utils.ExternalCommand
import org.slf4j.{Logger, LoggerFactory}
import versionsort.VersionHelper

import java.net.URL
import java.nio.file.{Files, Path, Paths}
import scala.util.matching.Regex
import scala.util.{Failure, Success, Try}

object AstGenRunner {

  private val logger = LoggerFactory.getLogger(classOf[AstGenRunner])

  /** Thrown if an AST generator ran but failed without producing any output.
    *
    * This is different from an input that contains no parsable files (astgen exits successfully, there is simply
    * nothing to report) and from individual files that astgen could not parse (astgen exits successfully and lists them
    * as skipped files). Silently continuing after such a failure would yield an empty CPG that is indistinguishable
    * from the CPG of a project without any code.
    */
  final class AstGenFailedException(message: String, cause: Throwable) extends RuntimeException(message, cause)

  /** Matches every path below a hidden folder, i.e., a folder whose name starts with a dot (e.g., `.cache`), and
    * nothing else. It has to match the whole path relative to the input directory, with either `/` or `\` as the
    * separator. The syntax is the common subset of Java, Go (RE2), .NET and Ruby.
    */
  val HiddenFolderExcludeRegex: String = """^(?:.*[/\\])?(?:\.[^/\\.][^/\\]*|\.\.[^/\\]+)[/\\].*$"""

  /** The exclude regex to hand to an AST generator: it never scans hidden folders, i.e., folders whose name starts with
    * a dot (e.g., `.cache`), in addition to what the user excluded. An AST generator that has an option for an exclude
    * regex must be called with this, no matter if the user excludes anything.
    *
    * @param userExcludeRegex
    *   the regex that matches the files to exclude, or empty for none.
    */
  def excludeRegexWithHiddenFolders(userExcludeRegex: String): String = {
    if (userExcludeRegex.isEmpty) HiddenFolderExcludeRegex
    else s"(?:$userExcludeRegex)|(?:$HiddenFolderExcludeRegex)"
  }

  /** Syntax of Java regexes that RE2, the regex engine of goastgen and, more or less, of Rust's `regex` crates,
    * rejects: look-around, atomic groups, backreferences and possessive quantifiers.
    */
  val Re2IncompatibleSyntax: Regex = """\(\?(?:[=!>]|<[=!])|\\[1-9]|[*+?}]\+""".r.unanchored

  trait AstGenRunnerResult {
    def parsedFiles: List[String]
    def skippedFiles: List[String]
  }

  /** @param parsedFiles
    *   the files parsed by the runner.
    * @param skippedFiles
    *   the files skipped by the runner.
    */
  case class DefaultAstGenRunnerResult(parsedFiles: List[String] = List.empty, skippedFiles: List[String] = List.empty)
      extends AstGenRunnerResult

  /** @param name
    *   the name of the AST gen executable, e.g., goastgen, dotnetastgen, swiftastgen, etc.
    * @param configPrefix
    *   the prefix of the executable's respective configuration path.
    * @param multiArchitectureBuilds
    *   whether there is a binary for specific architectures or not.
    * @param binEnvVar
    *   optional environment variable that may point to a user-provided binary location, e.g. `ASTGEN_BIN`.
    * @param versionFlag
    *   the CLI flag used to query the binary's version (or any flag whose successful exit indicates a working binary).
    * @param skipVersionComparison
    *   if true, only the successful exit of the version probe is required - the output is not compared against the
    *   configured version. Useful for binaries that do not expose a comparable version string.
    * @param versionConfigKey
    *   optional override for the `application.conf` key holding the required binary version. Defaults to
    *   `${configPrefix}.${name}_version` when not provided.
    *
    * This class must be abstract, because it determines the path of the ast gen binary from the class path location of
    * its derived class.
    */
  abstract class AstGenProgramMetaData(
    val name: String,
    val configPrefix: String,
    val multiArchitectureBuilds: Boolean = false,
    val binEnvVar: Option[String] = None,
    val versionFlag: String = "-version",
    val skipVersionComparison: Boolean = false,
    versionConfigKey: Option[String] = None
  ) {
    val packagePath: URL                 = getClass.getProtectionDomain.getCodeSource.getLocation
    val resolvedVersionConfigKey: String = versionConfigKey.getOrElse(s"$configPrefix.${name}_version")
  }

  def isExecutableFile(filePath: String): Boolean = {
    Paths.get(filePath) match {
      case path if !Files.exists(path) =>
        logger.warn(s"File '$filePath' does not exist.")
        false
      case path if !Files.isRegularFile(path) =>
        logger.warn(s"File '$filePath' is not a regular file.")
        false
      case path if !Files.isExecutable(path) =>
        logger.warn(s"File '$filePath' is not executable.")
        false
      case _ =>
        true
    }
  }
}

/** @param problems
  *   receives the non-fatal problems of a run, e.g., files the AST generator could not parse.
  */
abstract class AstGenRunner(
  metaData: AstGenProgramMetaData,
  config: X2CpgConfig[?],
  protected val problems: ProblemSink = ProblemSink.LogOnly
) {

  import io.joern.x2cpg.astgen.AstGenRunner.*

  // Suffixes for the binary based on OS & architecture
  protected val WinX86   = "win.exe"
  protected val WinArm   = "win-arm.exe"
  protected val LinuxX86 = "linux"
  protected val LinuxArm = "linux-arm"
  protected val MacX86   = "macos"
  protected val MacArm   = "macos-arm"

  protected val bazelRuleSuffixDefaults = Map(
    (OperatingSystemType.Windows, ArchitectureType.X86)   -> "_win_x86",
    (OperatingSystemType.Windows, ArchitectureType.ARMv8) -> "_win_arm",
    (OperatingSystemType.Linux, ArchitectureType.X86)     -> "_linux_x86",
    (OperatingSystemType.Linux, ArchitectureType.ARMv8)   -> "_linux_arm",
    (OperatingSystemType.Mac, ArchitectureType.X86)       -> "_macos_x86",
    (OperatingSystemType.Mac, ArchitectureType.ARMv8)     -> "_macos_arm"
  )

  protected val bazelRuleSuffixes = bazelRuleSuffixDefaults

  /** All the supported combinations of architectures.
    */
  protected val SupportedBinaries: Set[(OperatingSystemType, ArchitectureType)] = Set(
    Environment.OperatingSystemType.Windows -> Environment.ArchitectureType.X86,
    Environment.OperatingSystemType.Windows -> Environment.ArchitectureType.ARMv8,
    Environment.OperatingSystemType.Linux   -> Environment.ArchitectureType.X86,
    Environment.OperatingSystemType.Linux   -> Environment.ArchitectureType.ARMv8,
    Environment.OperatingSystemType.Mac     -> Environment.ArchitectureType.X86,
    Environment.OperatingSystemType.Mac     -> Environment.ArchitectureType.ARMv8
  )

  protected def bazelRunfileRepo(frontendName: String): String = {
    val suffix = bazelRuleSuffixes.getOrElse(
      (Environment.operatingSystem, Environment.architecture), {
        throw new UnsupportedOperationException(
          s"No compatible astgen binary for your operating system and architecture!"
        )
      }
    )
    s"${frontendName}_astgen$suffix"
  }

  /** Determines the name of the executable to run, based on the host system. Usually, AST GEN binaries support three
    * operating systems, and two architectures. Some binaries are multiplatform, in which case the suffix for x86 is
    * used for both architectures.
    */
  protected def executableName: String = {
    if (!SupportedBinaries.contains(Environment.operatingSystem -> Environment.architecture)) {
      throw new UnsupportedOperationException(s"No compatible binary of ${metaData.name} for your operating system!")
    } else {
      Environment.operatingSystem match {
        case Environment.OperatingSystemType.Windows => executableName(WinX86, WinArm)
        case Environment.OperatingSystemType.Linux   => executableName(LinuxX86, LinuxArm)
        case Environment.OperatingSystemType.Mac     => executableName(MacX86, MacArm)
        case Environment.OperatingSystemType.Unknown =>
          logger.warn("Could not detect OS version! Defaulting to 'Linux'.")
          executableName(LinuxX86, LinuxArm)
      }
    }
  }

  protected def executableName(x86Suffix: String, armSuffix: String): String = {
    if (metaData.multiArchitectureBuilds) {
      s"${metaData.name}-$x86Suffix"
    } else {
      Environment.architecture match {
        case Environment.ArchitectureType.X86   => s"${metaData.name}-$x86Suffix"
        case Environment.ArchitectureType.ARMv8 => s"${metaData.name}-$armSuffix"
      }
    }
  }

  /** Whether a `--exclude-regex` that only matches the absolute path still excludes a file. This is deprecated.
    *
    * Disabled by default, so that a regex is only interpreted relative to the input path. Override with `true` to keep
    * accepting absolute paths.
    */
  protected def allowLegacyAbsoluteExcludeRegex: Boolean = false

  private var legacyAbsoluteExcludeRegexWarned = false

  /** Whether `--exclude-regex` excludes `filePath`, see [[io.joern.x2cpg.utils.ExcludeRegex]].
    *
    * @param filePath
    *   the path of the source file, below the input path.
    */
  protected def isIgnoredByUserRegex(filePath: String): Boolean = {
    val regex = config.ignoredFilesRegex
    if (ExcludeRegex.matchesRelative(regex, filePath, config.inputPath)) {
      true
    } else if (allowLegacyAbsoluteExcludeRegex && ExcludeRegex.matchesLegacyAbsolute(regex, filePath)) {
      if (!legacyAbsoluteExcludeRegexWarned) {
        legacyAbsoluteExcludeRegexWarned = true
        val relativePath = SourceFiles.toRelativePath(filePath, config.inputPath)
        problems.warn(
          Category.Other,
          s"--exclude-regex '$regex' only matches the absolute path of '$relativePath'. " +
            "This is deprecated. The regex has to match the whole path relative to the input directory, " +
            "e.g., '.*/generated/.*' or 'src/generated/.*'.",
          logger = logger
        )
      }
      true
    } else {
      false
    }
  }

  protected def isIgnoredByUserConfig(filePath: String): Boolean = {
    lazy val isInIgnoredFiles = config.ignoredFiles.exists {
      case ignorePath if Files.isDirectory(Paths.get(ignorePath)) => filePath.startsWith(ignorePath)
      case ignorePath                                             => filePath == ignorePath
    }
    lazy val isInIgnoredFileRegex = isIgnoredByUserRegex(filePath)
    if (isInIgnoredFiles || isInIgnoredFileRegex) {
      logger.debug(s"'$filePath' ignored by user configuration")
      true
    } else {
      false
    }
  }

  /** The JSON files the AST generator wrote to `out`.
    *
    * `--exclude-regex` is deliberately not applied here: the names of these files end with `.json`, so a regex could
    * match them although it does not match the source file. [[fileFilter]] applies it to the path of the source file.
    */
  protected def astGenOutputFiles(
    out: Path,
    ignoredDefaultRegex: Option[Seq[Regex]] = None,
    ignoredFiles: Seq[String] = config.ignoredFiles
  ): List[String] =
    SourceFiles.determine(
      out.toString,
      Set(".json"),
      ignoredDefaultRegex = ignoredDefaultRegex,
      ignoredFilesPath = Option(ignoredFiles)
    )

  protected def filterFiles(files: List[String], out: Path): List[String] = files.filter(fileFilter(_, out))

  protected def fileFilter(file: String, out: Path): Boolean = {
    file.stripSuffix(".json").replace(out.toString, config.inputPath) match {
      case filePath if isIgnoredByUserConfig(filePath) => false
      case _                                           => true
    }
  }

  protected def skippedFiles(in: Path, astGenOut: List[String]): List[String]

  /** Logs on `logger` and records that the AST generator could not parse `file`, or only parsed it with problems.
    * Implementations of [[skippedFiles]] call this for every such file.
    *
    * @param file
    *   the file as printed by the AST generator, absolute or relative to the input path.
    * @param message
    *   what went wrong. It must not repeat `file`, which is logged and reported next to it.
    */
  protected def reportParseProblem(logger: Logger, file: String, message: String): Unit = {
    problems.warn(
      Category.FileParse,
      message,
      Some(SourceFiles.toRelativePathIfBelow(file, config.inputPath)),
      logger = logger
    )
  }

  protected def runAstGenNative(in: String, out: Path, exclude: String, include: String): Try[Seq[String]]

  // Lazy so path resolution and the version probe run at most once per runner instance.
  protected lazy val astGenCommand: String = {
    val conf          = ConfigFactory.load
    val astGenVersion = conf.getString(metaData.resolvedVersionConfigKey)
    val resolvedPath  = resolveAstGenPath(astGenVersion)
    logger.info(s"Using ${metaData.name} from '$resolvedPath'")
    // Do NOT absolutise a bare name. resolveAstGenPath returns `metaData.name` -- a name with no
    // separator -- to mean "found on the system PATH". Paths.get(name).toAbsolutePath resolves that
    // against the process working directory, turning "on PATH" into "in the current directory", so
    // the binary is looked for at <cwd>/astgen and the run fails with
    //   Cannot run program "<cwd>/astgen" ... error: 2 (No such file or directory)
    // even though it is on PATH. Leave a bare name bare and let the process launcher do the lookup.
    if (Paths.get(resolvedPath).getNameCount == 1 && !Paths.get(resolvedPath).isAbsolute) resolvedPath
    else Paths.get(resolvedPath).toAbsolutePath.toString
  }

  /** Resolution order:
    *
    *   - user-provided path via `metaData.binEnvVar` (if set and binary passes the version probe)
    *   - binary on the system `PATH` named `metaData.name` (if it passes the version probe)
    *   - bundled binary at `$executableDir/$executableName`
    */
  private def resolveAstGenPath(astGenVersion: String): String = {
    binFromEnvVar
      .filter(path => hasCompatibleAstGenVersion(astGenVersion, Option(path)))
      .orElse(Option.when(hasCompatibleAstGenVersion(astGenVersion, None))(metaData.name))
      .orElse {
        val runfileRepo = bazelRunfileRepo(metaData.configPrefix)
        val path        = JoernRunfilesLocator.resolve(s"$runfileRepo/file/downloaded")
        path
      }
      .getOrElse {
        val localPath = s"$executableDir/$executableName"
        if (AstGenRunner.isExecutableFile(localPath)) {
          localPath
        } else {
          val envHint =
            metaData.binEnvVar
              .map(envVar => s" or set the environment variable $envVar to a working binary")
              .getOrElse("")
          logger.error(s"""Local ${metaData.name} binary not found at '$localPath' or is not executable!
               |Please make sure to have a compatible ${metaData.name} version installed and available on this system$envHint.
               |""".stripMargin)
          scala.sys.exit(1)
        }
      }
  }

  private def binFromEnvVar: Option[String] = metaData.binEnvVar.flatMap(scala.util.Properties.envOrNone).flatMap {
    case path if Files.isDirectory(Paths.get(path)) => Some(Paths.get(path).resolve(metaData.name).toString)
    case path if Files.exists(Paths.get(path))      => Some(Paths.get(path).toString)
    case _                                          => None
  }

  /** Runs astgen via [[runAstGenNative]] and decides what the outcome means. This is the single place that does so:
    * implementations must call this instead of [[runAstGenNative]] and never deal with a failed run themselves.
    *
    *   - astgen succeeded: its output lines are returned. Files it could not parse are part of them and are reported
    *     through [[skippedFiles]]; a project without any parsable files is valid and not a failure.
    *   - astgen failed but wrote at least one JSON file: the run is partial. A warning is logged and the files that
    *     exist are used. No output lines are available in this case.
    *   - astgen failed and wrote nothing: an [[AstGenRunner.AstGenFailedException]] is thrown.
    *
    * A missing or non-executable astgen binary is not covered here, see `resolveAstGenPath`.
    *
    * @param in
    *   the input directory handed to astgen
    * @param out
    *   the directory astgen writes its JSON files to
    * @return
    *   the output lines of astgen, to be passed to [[skippedFiles]]
    */
  protected def runAstGen(in: String, out: Path, exclude: String, include: String): Seq[String] = {
    runAstGenNative(in, out, exclude, include) match {
      case Success(output)                                                          => output
      case Failure(f) if SourceFiles.determine(out.toString, Set(".json")).nonEmpty =>
        problems.warn(
          Category.ExternalTool,
          s"Running ${metaData.name} failed, continuing with the files it did produce",
          cause = Some(f),
          logger = logger
        )
        Seq.empty
      case Failure(f) =>
        throw new AstGenFailedException(s"Running ${metaData.name} on '$in' failed without producing any output", f)
    }
  }

  def execute(out: Path): AstGenRunnerResult = {
    val in = Paths.get(config.inputPath)
    logger.info(s"Running ${metaData.name} on '${config.inputPath}'")
    val result  = runAstGen(config.inputPath, out, config.ignoredFilesRegex.toString(), "")
    val parsed  = filterFiles(astGenOutputFiles(out), out)
    val skipped = skippedFiles(in, result.toList)
    DefaultAstGenRunnerResult(parsed, skipped)
  }

  def executableDir: String =
    ExternalCommand.executableDir(Paths.get(metaData.packagePath.toURI)).resolve("astgen").toString

  def hasCompatibleAstGenVersion(compatibleVersion: String, path: Option[String]): Boolean = {
    val command      = path.getOrElse(metaData.name)
    val workingDir   = path.flatMap(binPath => Option(Paths.get(binPath).getParent))
    val debugMsgPath = path.getOrElse("PATH")
    ExternalCommand
      .run(
        Seq(command, metaData.versionFlag),
        workingDir,
        additionalContext =
          s"version probe for ${metaData.name} at '$debugMsgPath' - failure is expected if binary is not available there"
      )
      .successOption match {
      case Some(_) if metaData.skipVersionComparison =>
        logger.debug(s"Using ${metaData.name} from '$debugMsgPath'")
        true
      case Some(out) =>
        // A clap --version prints "<name> <version>".
        val installedVersion = out.mkString.strip().stripPrefix(s"${metaData.name} ")
        if (
          installedVersion != "unknown" &&
          Try(VersionHelper.compare(installedVersion, compatibleVersion)).toOption.getOrElse(-1) >= 0
        ) {
          logger.debug(s"Using ${metaData.name} v$installedVersion from '$debugMsgPath'")
          true
        } else {
          logger.debug(
            s"Found ${metaData.name} v$installedVersion in '$debugMsgPath' but ${metaData.name} requires at least v$compatibleVersion"
          )
          false
        }
      case _ =>
        false
    }
  }

}
