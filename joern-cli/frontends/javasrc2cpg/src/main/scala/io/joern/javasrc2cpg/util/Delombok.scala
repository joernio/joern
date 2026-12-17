package io.joern.javasrc2cpg.util

import io.joern.javasrc2cpg.util.Delombok.DelombokMode.*
import io.joern.x2cpg.report.{Category, Problem, ProblemSink, Severity}
import io.joern.x2cpg.utils.ConcurrentTaskUtil
import io.shiftleft.semanticcpg.utils.FileUtil.*
import io.shiftleft.semanticcpg.utils.{ExternalCommand, FileUtil}
import org.slf4j.LoggerFactory

import java.io.File
import java.nio.file.{Files, Path, Paths}
import scala.util.Failure
import scala.util.Success
import scala.util.Try

object Delombok {

  enum DelombokMode {
    case NoDelombok // Don't run delombok at all.
    case Default
    case TypesOnly
    case RunDelombok
  }

  case class DelombokRunResult(path: Path, isDelombokedPath: Boolean)

  /** Per-invocation inputs for [[delombokPackageRoot]]. All absolute paths are already normalised. */
  case class DelombokInvocation(projectDir: Path, relativePackageRoot: Path, absRoot: Path, absPeerRoots: Seq[Path])

  private val logger = LoggerFactory.getLogger(this.getClass)

  private def javaExecutableIn(javaHome: String): Option[String] = {
    val executableName = if (scala.util.Properties.isWin) "java.exe" else "java"
    val javaExecutable = Paths.get(javaHome, "bin", executableName)

    Option.when(Files.isExecutable(javaExecutable)) {
      javaExecutable.absolutePathAsString
    }
  }

  /** Resolves the java executable used to run delombok, in order of preference: the JVM running joern (the bundled JVM
    * when launched through the packaged script), then `JAVA_HOME`, then `java` on the PATH.
    */
  private def systemJavaPath: String = {
    val javaHomes = Seq(
      "java.home system property" -> Option(System.getProperty("java.home")),
      "JAVA_HOME"                 -> sys.env.get("JAVA_HOME")
    )
    val resolved = javaHomes.view.flatMap { case (source, javaHome) =>
      javaHome.flatMap(javaExecutableIn).map(executable => source -> executable)
    }.headOption

    resolved match {
      case Some((source, executable)) =>
        logger.debug(s"Using java executable from $source for delombok: $executable")
        executable
      case None =>
        logger.debug("No usable java.home or JAVA_HOME found, using `java` from the PATH for delombok")
        "java"
    }
  }

  private def delombokToTempDirCommand(
    inputPath: Path,
    outputDir: Path,
    analysisJavaHome: Option[String],
    dependencies: List[String],
    peerSourceRoots: Seq[Path],
    problems: ProblemSink
  ) = {
    val javaPath = analysisJavaHome.getOrElse(systemJavaPath)
    // In SBT 2.x forked tests, java.class.path only contains SBT worker jars; the real test/compile
    // classpath lives on the context URLClassLoader. Collect from both sources so this works in all
    // environments (packaged jar, SBT 2.x, IDE test runners).
    def collectLoaderEntries(cl: ClassLoader): List[String] = cl match {
      case null                           => Nil
      case urlCl: java.net.URLClassLoader =>
        urlCl.getURLs.toList
          .flatMap(url => Try(Paths.get(url.toURI).toAbsolutePath.toString).toOption) ++
          collectLoaderEntries(urlCl.getParent)
      case other => collectLoaderEntries(other.getParent)
    }
    val javaClassPathEntries =
      Option(System.getProperty("java.class.path")).filter(_.nonEmpty).toList.flatMap(_.split(File.pathSeparator))
    val ownEntries =
      (javaClassPathEntries ++ collectLoaderEntries(Thread.currentThread().getContextClassLoader)).distinct
    // Ask the classloader where lombok.launch.Main came from — this is more robust than a filename
    // heuristic, which breaks under packaging layouts that rename jars (e.g. sbt-native-packager's
    // `org.projectlombok.lombok-<version>.jar`) or fat-jar setups. `Class.forName` is used because
    // `lombok.launch.Main` is package-private and can't be referenced with `classOf`.
    val bundledLombokEntry: Option[String] = Try {
      val cls      = Class.forName("lombok.launch.Main")
      val location = cls.getProtectionDomain.getCodeSource.getLocation
      Paths.get(location.toURI).toAbsolutePath.normalize.toString
    }.toOption
    val (lombokEntries, otherEntries) = bundledLombokEntry match {
      case Some(entry) =>
        val (found, rest) = ownEntries.partition(ent => Paths.get(ent).toAbsolutePath.normalize.toString == entry)
        // Jar resolved via classloader but not yet in ownEntries — add it directly (SBT 2.x edge case).
        if (found.nonEmpty) (found, rest) else (List(entry), ownEntries)
      case None => (Nil, ownEntries)
    }
    if (bundledLombokEntry.isEmpty) {
      problems.warn(
        Category.ExternalTool,
        "Could not locate joern's bundled lombok jar on the classpath. If a project dependency supplies a " +
          "lombok version incompatible with the analysis JDK, delombok may fail.",
        logger = logger
      )
    }
    // Prepend the bundled lombok so the classloader resolves it before any project-supplied lombok in
    // `dependencies`. Order: bundled lombok, project dependencies, everything else from ownClasspath.
    val fullClasspath = (lombokEntries ++ dependencies ++ otherEntries).mkString(File.pathSeparator)
    val classPathArg  = Try(FileUtil.newTemporaryFile("classpath")) match {
      case Success(file) =>
        FileUtil.deleteOnExit(file)
        // Write classpath to a file to work around Windows length limits.
        Files.writeString(file, fullClasspath)
        s"@${file.absolutePathAsString}"

      case Failure(t) =>
        problems.warn(
          Category.ExternalTool,
          "Failed to create classpath file for delombok execution. Results may be missing on Windows systems",
          cause = Some(t),
          logger = logger
        )
        fullClasspath
    }
    // `--sourcepath` can grow past Windows' command-length limit on large projects, so route it through
    // a `@argfile` the same way we do for `-cp`. The java launcher expands `@file` before dispatching
    // to `lombok.launch.Main`, so delombok itself sees an already-tokenised `--sourcepath <paths>`.
    val sourcepathArgs =
      if (peerSourceRoots.isEmpty) Nil
      else {
        val fullSourcePath = peerSourceRoots.map(_.toString).mkString(File.pathSeparator)
        Try(FileUtil.newTemporaryFile("sourcepath")) match {
          case Success(file) =>
            FileUtil.deleteOnExit(file)
            Files.writeString(file, s"--sourcepath\n$fullSourcePath")
            Seq(s"@${file.absolutePathAsString}")

          case Failure(t) =>
            problems.warn(
              Category.ExternalTool,
              "Failed to create sourcepath file for delombok execution. Results may be missing on Windows systems",
              cause = Some(t),
              logger = logger
            )
            Seq("--sourcepath", fullSourcePath)
        }
      }
    val command =
      Seq(
        javaPath,
        "-cp",
        classPathArg,
        "lombok.launch.Main",
        "delombok",
        inputPath.absolutePathAsString,
        "--verbose"
      ) ++ sourcepathArgs ++ Seq("-d", outputDir.absolutePathAsString)
    logger.debug(s"Executing delombok with command ${command.mkString(" ")}")
    command
  }

  def delombokPackageRoot(
    delombokInvocation: DelombokInvocation,
    delombokTempDir: Path,
    analysisJavaHome: Option[String],
    dependencies: List[String],
    problems: ProblemSink = ProblemSink.LogOnly
  ): Try[String] = {
    val rootIsFile = Files.isRegularFile(delombokInvocation.projectDir.resolve(delombokInvocation.relativePackageRoot))
    val relativeOutputPath =
      if (rootIsFile) Option(delombokInvocation.relativePackageRoot.getParent).map(_.toString).getOrElse(".")
      else delombokInvocation.relativePackageRoot.toString
    val inputDir = delombokInvocation.projectDir.resolve(delombokInvocation.relativePackageRoot)

    val childPath = (delombokTempDir / relativeOutputPath).toAbsolutePath.normalize()

    Try(childPath.createWithParentsIfNotExists(asDirectory = true)).flatMap { packageOutputDir =>
      val result =
        ExternalCommand.run(
          delombokToTempDirCommand(
            inputDir,
            packageOutputDir,
            analysisJavaHome,
            dependencies,
            delombokInvocation.absPeerRoots,
            problems
          )
        )
      if (!result.successful) {
        // Always log the unfiltered stdout/stderr if delombok exited with a non-zero code
        result.logIfFailed()
        // already logged by `logIfFailed`
        problems.record(
          Problem(
            Severity.Warning,
            Category.ExternalTool,
            "Delombok failed",
            Some(delombokInvocation.relativePackageRoot.toString)
          )
        )
      } else {
        // Exit 0: filter out error logs that reference peer roots (these will be logged anyways when the peer is
        // delomboked), then log the remainder as a DEBUG if non-empty.
        val filteredStdErr = DelombokStderrFilter.filter(delombokInvocation.absRoot, result.stdErr)
        if (filteredStdErr.nonEmpty) {
          logger.debug(s"Delombok emitted diagnostics for $inputDir:\n${filteredStdErr.mkString("\n")}")
        }
      }
      // Call `toTry` on the original result so the failure message (used downstream) still
      // contains the full unfiltered stderr.
      result.toTry.map(_ => delombokTempDir.absolutePathAsString)
    }
  }

  def run(
    inputPath: Path,
    fileInfo: List[SourceParser.FileInfo],
    analysisJavaHome: Option[String],
    dependencies: List[String],
    problems: ProblemSink = ProblemSink.LogOnly
  ): DelombokRunResult = {
    if (dependencies.isEmpty) {
      problems.warn(
        Category.ExternalTool,
        "Running delombok without any project dependencies on the classpath. Delombok may fail to resolve " +
          "symbols from third-party libraries used in Lombok-annotated code. If you did not pass " +
          "--fetch-dependencies, re-run with it. If you did, dependency resolution may have failed — " +
          "check earlier logs.",
        logger = logger
      )
    }
    Try(Files.createTempDirectory("delombok")) match {
      case Failure(_) =>
        problems.warn(
          Category.ExternalTool,
          "Could not create temporary directory for delombok output. Scanning original sources instead",
          logger = logger
        )
        DelombokRunResult(inputPath, false)

      case Success(tempDir) =>
        FileUtil.deleteOnExit(tempDir)
        val packageRoots         = PackageRootFinder.packageRootsFromFiles(inputPath, fileInfo).distinct
        val absolutePackageRoots = packageRoots.map(_.toAbsolutePath)
        ConcurrentTaskUtil.parForeach(packageRoots) { relativeRoot =>
          val absoluteRoot      = relativeRoot.toAbsolutePath
          val absolutePeerRoots = absolutePackageRoots.filterNot(_ == absoluteRoot)
          delombokPackageRoot(
            DelombokInvocation(inputPath, relativeRoot, absoluteRoot, absolutePeerRoots),
            tempDir,
            analysisJavaHome,
            dependencies,
            problems
          )
        }
        DelombokRunResult(tempDir, true)
    }
  }

  def parseDelombokModeOption(delombokModeStr: Option[String]): DelombokMode = {
    delombokModeStr.map(_.toLowerCase) match {
      case None                 => Default
      case Some("no-delombok")  => NoDelombok
      case Some("default")      => Default
      case Some("types-only")   => TypesOnly
      case Some("run-delombok") => RunDelombok
      case Some(value)          =>
        logger.warn(s"Found unrecognised delombok mode `$value`. Using default instead.")
        Default
    }
  }
}
