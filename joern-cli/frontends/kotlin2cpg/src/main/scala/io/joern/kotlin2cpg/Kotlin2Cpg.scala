package io.joern.kotlin2cpg

import io.joern.javasrc2cpg.JavaSrc2Cpg
import io.joern.kotlin2cpg.compiler.CompilerAPI
import io.joern.kotlin2cpg.compiler.ErrorLoggingMessageCollector
import io.joern.kotlin2cpg.files.SourceFilesPicker
import io.joern.kotlin2cpg.interop.JavaSrcInterop
import io.joern.kotlin2cpg.jar4import.UsesService
import io.joern.kotlin2cpg.passes.*
import io.joern.kotlin2cpg.types.{ContentSourcesPicker, TypeInfoProvider}
import io.joern.x2cpg.SourceFiles
import io.joern.x2cpg.X2CpgFrontend
import io.joern.x2cpg.X2Cpg.withNewEmptyCpg
import io.joern.x2cpg.passes.frontend.MetaDataPass
import io.joern.x2cpg.report.{Category, ScanReport}
import io.joern.x2cpg.passes.frontend.TypeNodePass
import io.joern.x2cpg.utils.dependency.{
  DependencyResolverV2,
  DependencyResolver,
  DependencyResolverParams,
  GradleConfigKeys,
  GradleDependencies
}
import io.shiftleft.semanticcpg.utils.FileUtil.*
import io.joern.x2cpg.SourceFiles.filterFile
import io.shiftleft.codepropertygraph.generated.Cpg
import io.shiftleft.codepropertygraph.generated.Languages
import io.shiftleft.semanticcpg.utils.FileUtil
import io.shiftleft.utils.IOUtils
import org.jetbrains.kotlin.cli.common.CLIConfigurationKeys
import org.jetbrains.kotlin.cli.common.config.KotlinSourceRoot
import org.jetbrains.kotlin.cli.jvm.compiler.{
  CoreEnvironmentUtilsKt,
  KotlinCoreEnvironment,
  KotlinToJVMBytecodeCompiler
}
import org.jetbrains.kotlin.com.intellij.openapi.util.Disposer
import org.jetbrains.kotlin.config.{CommonConfigurationKeys, CompilerConfiguration}
import org.jetbrains.kotlin.psi.KtFile
import org.jetbrains.kotlin.resolve.BindingContext
import org.slf4j.LoggerFactory

import java.nio.file.Files
import java.nio.file.Paths
import java.util.regex.Pattern
import scala.jdk.CollectionConverters.CollectionHasAsScala
import scala.jdk.CollectionConverters.EnumerationHasAsScala
import scala.jdk.StreamConverters.StreamHasToScala
import scala.util.{Failure, Try}
import scala.util.matching.Regex

object Kotlin2Cpg {

  private val logger                        = LoggerFactory.getLogger(getClass)
  private val JarExtension: String          = ".jar"
  private val ImportPattern: Regex          = ".*import([^;]*).*".r
  val DefaultIgnoredFilesRegex: List[Regex] = JavaSrc2Cpg.DefaultIgnoredFilesRegex

  private val defaultKotlinStdlibContentRootJarPaths = Seq(
    DefaultContentRootJarPath("jars/kotlin-stdlib-1.9.0.jar", isResource = true),
    DefaultContentRootJarPath("jars/kotlin-stdlib-common-1.9.0.jar", isResource = true),
    DefaultContentRootJarPath("jars/kotlin-stdlib-jdk8-1.9.0.jar", isResource = true)
  )

  def postProcessingPass(cpg: Cpg): Unit = {
    new KotlinTypeRecoveryPassGenerator(cpg).generate().foreach(_.createAndApply())
    new KotlinTypeHintCallLinker(cpg).createAndApply()
  }

}

case class KtFileWithMeta(f: KtFile, relativizedPath: String, filename: String)
case class FileContentAtPath(content: String, relativizedPath: String, filename: String)

class Kotlin2Cpg extends X2CpgFrontend with UsesService {
  override type ConfigType = Config
  override val defaultConfig: Config = Frontend.defaultConfig.copy()

  import Kotlin2Cpg.*

  private def checkSourceDir(sourceDir: String): Unit = {
    if (!Files.exists(Paths.get(sourceDir))) {
      println(s"The specified input path `$sourceDir` is not a file that exists. Exiting.")
      System.exit(1)
    }
    if (!Files.isDirectory(Paths.get(sourceDir))) {
      println(s"The specified input path `$sourceDir` is not a directory. Exiting.")
      System.exit(1)
    }
  }

  private def logMaxHeapSize(): Unit = {
    val maxHeapSize          = Runtime.getRuntime.maxMemory()
    val formattedMaxHeapSize = String.format("%,.2f", maxHeapSize / (1024 * 1024 * 1024).toDouble)
    logger.info(s"Max heap size currently set to `${formattedMaxHeapSize}GB`.")
  }

  private def gatherFilesWithKtExtension(sourceDir: String, config: Config): List[String] = {
    val filesWithKtExtension = SourceFiles.determine(
      sourceDir,
      Set(".kt"),
      ignoredFilesRegex = Option(config.ignoredFilesRegex),
      ignoredFilesPath = Option(config.ignoredFiles),
      ignoredDefaultRegex = Option(config.defaultIgnoredFilesRegex)
    )
    if (filesWithKtExtension.isEmpty) {
      println(s"The provided input directory does not contain files ending in '.kt' `$sourceDir`. Exiting.")
      System.exit(1)
    }
    filesWithKtExtension
  }

  private def gatherFilesWithJavaExtension(sourceDirs: List[String], config: Config): List[String] = {
    val filesWithJavaExtension = sourceDirs.flatMap { sourceDir =>
      SourceFiles.determine(
        sourceDir,
        Set(".java"),
        ignoredFilesRegex = Option(config.ignoredFilesRegex),
        ignoredFilesPath = Option(config.ignoredFiles),
        ignoredDefaultRegex = Option(config.defaultIgnoredFilesRegex)
      )
    }.distinct
    if (filesWithJavaExtension.nonEmpty) {
      logger.info(s"Found ${filesWithJavaExtension.size} files with the `.java` extension.")
    }
    filesWithJavaExtension
  }

  private def gatherMavenCoordinates(sourceDir: String, config: Config, report: ScanReport): Seq[String] = {
    if (config.generateNodesForDependencies) {
      logger.info(s"Fetching maven coordinates.")
      fetchMavenCoordinates(sourceDir, config, report)
    } else Seq()
  }

  private def gatherJarsOfDependencies(
    sourceDir: String,
    config: Config,
    filesWithJavaExtension: List[String],
    enableX2cpgDependencies: Boolean,
    report: ScanReport
  ): Seq[DefaultContentRootJarPath] = {
    val jar4ImportServiceOpt = config.jar4importServiceUrl.flatMap(reachableServiceMaybe)
    val dependencies         = {
      if (jar4ImportServiceOpt.isDefined) {
        val filesWithKtExtension = gatherFilesWithKtExtension(sourceDir, config)
        val importNames          = importNamesForFilesAtPaths(filesWithKtExtension ++ filesWithJavaExtension)
        logger.trace(s"Found imports: `$importNames`")
        dependenciesFromService(jar4ImportServiceOpt.get, importNames)
      } else if (enableX2cpgDependencies) {
        downloadDependencies(sourceDir, config, report)
      } else {
        logger.info(s"Not downloading any dependencies.")
        Seq()
      }
    }

    dependencies.map { path =>
      DefaultContentRootJarPath(path, isResource = false)
    }
  }

  private def gatherJarsFromStdLib(config: Config): Seq[DefaultContentRootJarPath] = {
    if (config.withStdlibJarsInClassPath) {
      defaultKotlinStdlibContentRootJarPaths
    } else {
      Seq()
    }
  }

  private def gatherJarsFromConfigClassPath(config: Config, report: ScanReport): Seq[DefaultContentRootJarPath] = {
    val jarsAtConfigClassPath = findJarsIn(config.classpath)
    if (config.classpath.nonEmpty) {
      if (jarsAtConfigClassPath.nonEmpty) {
        logger.info(s"Found ${jarsAtConfigClassPath.size} jars in the specified classpath.")
      } else {
        report.warn(Category.DependencyResolution, "No jars found in the specified classpath", logger = logger)
      }
    }
    jarsAtConfigClassPath.map { path => DefaultContentRootJarPath(path, isResource = false) }
  }

  private def gatherDirsForSourcesToCompile(sourceDirs: List[String], report: ScanReport): Seq[String] = {
    sourceDirs.flatMap(ContentSourcesPicker.dirsForRoot) match {
      case Nil =>
        report.warn(Category.Other, "The list of directories to analyze is empty", logger = logger)
        Nil
      case sources => sources
    }
  }

  private def gatherSourceFiles(
    sourceDir: String,
    config: Config,
    environment: KotlinCoreEnvironment,
    allowParentTraversal: Boolean
  ): Iterable[KtFileWithMeta] = {
    val sourceEntries = entriesForSources(environment.getSourceFiles.asScala, sourceDir, allowParentTraversal)
    val sourceFiles   = sourceEntries.filter(entry =>
      SourceFiles.filterFile(
        entry.filename,
        config.inputPath,
        ignoredFilesRegex = Option(config.ignoredFilesRegex),
        ignoredFilesPath = Option(config.ignoredFiles),
        ignoredDefaultRegex = Option(config.defaultIgnoredFilesRegex)
      )
    )
    sourceFiles
  }

  private def runJavaSrcInterop(
    cpg: Cpg,
    config: Config,
    filesWithJavaExtension: List[String],
    kotlinAstCreatorTypes: Set[String],
    report: ScanReport
  ): Set[String] = {
    if (config.includeJavaSourceFiles && filesWithJavaExtension.nonEmpty) {
      val javaAstCreator = JavaSrcInterop.astCreationPass(config.inputPath, filesWithJavaExtension, cpg, report)
      javaAstCreator.createAndApply()
      val javaAstCreatorTypes = javaAstCreator.usedTypes()

      javaAstCreator.sourceParser.cleanupDelombokOutput()
      javaAstCreator.clearJavaParserCaches()

      javaAstCreatorTypes
    } else {
      Set.empty
    }
  }

  def createCpg(config: Config): Try[Cpg] = createCpg(config, new ScanReport())

  override def createCpg(config: Config, report: ScanReport): Try[Cpg] = {
    withNewEmptyCpg(config.outputPath, config) { (cpg, config) =>
      val sourceDir = config.inputPath
      logger.info(s"Starting CPG generation for input directory '$sourceDir'.")

      checkSourceDir(sourceDir)
      logMaxHeapSize()

      val (dependencyJars, sourceRoots, filesWithJavaExtension, v2Active) =
        resolveDependencies(sourceDir, config, report)

      val mavenCoordinates        = gatherMavenCoordinates(sourceDir, config, report)
      val stdlibJars              = gatherJarsFromStdLib(config)
      val classPathJars           = gatherJarsFromConfigClassPath(config, report)
      val dirsForSourcesToCompile = gatherDirsForSourcesToCompile(sourceRoots, report)
      val dependencyContentRoots  = stdlibJars ++ classPathJars ++ dependencyJars

      val environment = CompilerAPI.makeEnvironment(
        dirsForSourcesToCompile,
        filesWithJavaExtension,
        dependencyContentRoots,
        new ErrorLoggingMessageCollector,
        report
      )

      val configFiles = entriesForConfigFiles(SourceFilesPicker.configFiles(sourceDir), sourceDir)

      new MetaDataPass(cpg, Languages.KOTLIN, config.inputPath).createAndApply()

      // a BindingContext only knows the PSI elements of the environment it was created from
      val (analyzedEnvironment, bindingContext) =
        createBindingContext(environment)
          .map(environment -> _)
          .recoverWith { exception =>
            if (dependencyContentRoots != stdlibJars) {
              report.warn(
                Category.ExternalTool,
                "Kotlin compiler analysis failed with exception",
                cause = Some(exception),
                logger = logger
              )
              logger.warn("Fallback: Reconfiguring kotlin compiler environment without dependencies")

              val fallbackEnvironment = CompilerAPI.makeEnvironment(
                dirsForSourcesToCompile,
                filesWithJavaExtension,
                stdlibJars,
                new ErrorLoggingMessageCollector,
                report
              )
              val fallbackBindingContext = createBindingContext(fallbackEnvironment)
              if (fallbackBindingContext.isFailure) {
                Disposer.dispose(fallbackEnvironment.getProjectEnvironment.getParentDisposable)
              }
              fallbackBindingContext.map(fallbackEnvironment -> _)
            } else {
              Failure(exception)
            }
          }
          .recover { exception =>
            report.error(
              Category.ExternalTool,
              "Kotlin compiler analysis failed with exception",
              cause = Some(exception),
              logger = logger
            )
            environment -> BindingContext.EMPTY
          }
          .get

      val sourceFiles = gatherSourceFiles(sourceDir, config, analyzedEnvironment, v2Active)

      val astCreator =
        new AstCreationPass(sourceFiles, bindingContext, cpg, config.disableFileContent, report)(
          config.schemaValidation
        )
      astCreator.createAndApply()

      new SamTypeDeclPass(cpg, astCreator.samInfoEntries())(config.schemaValidation).createAndApply()

      Seq(environment, analyzedEnvironment).distinct.foreach { usedEnvironment =>
        Disposer.dispose(usedEnvironment.getProjectEnvironment.getParentDisposable)
      }

      val kotlinAstCreatorTypes = astCreator.usedTypes()
      val javaAstCreatorTypes   = runJavaSrcInterop(cpg, config, filesWithJavaExtension, kotlinAstCreatorTypes, report)
      val allAstCreatorTypes    = kotlinAstCreatorTypes ++ javaAstCreatorTypes

      TypeNodePass.withRegisteredTypes(allAstCreatorTypes, cpg).createAndApply()

      new ConfigPass(configFiles, cpg).createAndApply()
      new DependenciesFromMavenCoordinatesPass(mavenCoordinates, cpg).createAndApply()
    }
  }

  private def importNamesForFilesAtPaths(paths: Seq[String]): Seq[String] = {
    paths.flatMap { x =>
      val file = Paths.get(x)
      Files.lines(file).filter(_.startsWith("import")).toScala(Seq).map(ImportPattern.replaceAllIn(_, "$1").trim)
    }
  }

  // Owns the V2-enablement decision, the V2 invocation, and the V1 fallback. Returns
  // (dependencyJars, sourceRoots, filesWithJavaExtension, v2Active) so the caller can
  // proceed straight to CPG construction without further branching on V2 state. This will
  // eventually be moved into DependencyResolverV2 when it is clear what can be shared
  // with javasrc2cpg and what is kotlin-specific.
  private def resolveDependencies(
    sourceDir: String,
    config: Config,
    report: ScanReport
  ): (Seq[DefaultContentRootJarPath], List[String], List[String], Boolean) = {
    val v2Requested = DependencyResolverV2.isRequested(config.enableDependencyResolverV2)

    val v2Result = Option
      .when(v2Requested) {
        DependencyResolverV2.resolve(sourceDir, DependencyResolverParams(Map.empty, gatherGradleParams(config)), report)
      }
      .flatten

    v2Result match {
      case Some((v2SourceRoots, v2DependencyJars)) =>
        val sourceRootsList = v2SourceRoots.map(_.absolutePathAsString).toList
        val javaFiles       = gatherFilesWithJavaExtension(sourceRootsList, config)
        val jarContentRoots =
          v2DependencyJars
            .map(jarPath => DefaultContentRootJarPath(jarPath.absolutePathAsString, isResource = false))
            .toSeq
        (jarContentRoots, sourceRootsList, javaFiles, true)

      case None =>
        if (v2Requested) {
          report.warn(
            Category.DependencyResolution,
            "Falling back to dependency resolver v1 as v2 could not resolve correctly",
            logger = logger
          )
        }
        val javaFiles      = gatherFilesWithJavaExtension(List(sourceDir), config)
        val dependencyJars =
          gatherJarsOfDependencies(sourceDir, config, javaFiles, v2Requested || config.downloadDependencies, report)
        (dependencyJars, List(sourceDir), javaFiles, false)
    }
  }

  private def gatherGradleParams(config: Config) = {
    Map(
      GradleConfigKeys.ProjectName       -> config.gradleProjectName,
      GradleConfigKeys.ConfigurationName -> config.gradleConfigurationName,
      GradleConfigKeys.AndroidVariant    -> sys.env.get(DependencyResolverV2.AndroidVariantEnvVar)
    ).collect { case (key, Some(value)) => (key, value) }
  }

  private def downloadDependencies(sourceDir: String, config: Config, report: ScanReport): Seq[String] = {
    val gradleParams   = gatherGradleParams(config)
    val resolverParams = DependencyResolverParams(Map.empty, gradleParams)

    DependencyResolver.getDependencies(Paths.get(sourceDir), resolverParams, report) match {
      case Some(deps) =>
        logger.info(s"Using ${deps.size} dependency jars.")
        deps
      case None =>
        report.warn(Category.DependencyResolution, "Could not fetch the dependencies of the project", logger = logger)
        println("Could not fetch dependencies when explicitly asked to.")
        Seq()
    }
  }

  private def fetchMavenCoordinates(sourceDir: String, config: Config, report: ScanReport): Seq[String] = {
    val gradleParams   = gatherGradleParams(config)
    val resolverParams = DependencyResolverParams(Map.empty, gradleParams)

    DependencyResolver.getCoordinates(Paths.get(sourceDir), resolverParams, report) match {
      case Some(coordinates) =>
        logger.info(s"Found ${coordinates.size} maven coordinates.")
        coordinates.toSeq
      case None =>
        report.warn(Category.DependencyResolution, "Could not fetch the coordinates of the project", logger = logger)
        println("Could not fetch coordinates when explicitly asked to.")
        Seq()
    }
  }

  private def findJarsIn(dirs: Set[String]) = {
    dirs.foldLeft(Seq[String]())((acc, classpathEntry) => {
      val path  = Paths.get(classpathEntry)
      val files =
        if (Files.isDirectory(path))
          path.walk().filterNot(_ == path).filter(_.extension().getOrElse("") == JarExtension).map(_.toString)
        else Seq()
      acc ++ files
    })
  }

  private def entriesForSources(
    files: Iterable[KtFile],
    relativeTo: String,
    allowParentTraversal: Boolean
  ): Iterable[KtFileWithMeta] = {
    val filesWithMeta = for {
      file    <- files
      relPath <- Try(SourceFiles.toRelativePath(file.getVirtualFilePath, relativeTo, allowParentTraversal)).toOption
    } yield KtFileWithMeta(file, relPath, file.getVirtualFilePath)
    filesWithMeta.filterNot { fwp =>
      // TODO: add test for this type of filtering
      // TODO: support Windows paths
      val willFilter = SourceFilesPicker.shouldFilter(fwp.relativizedPath)
      if (willFilter) {
        logger.debug(s"Filtered file at '${fwp.f.getVirtualFilePath}'.")
      }
      willFilter
    }
  }

  private def entriesForConfigFiles(paths: Seq[String], sourceDir: String): Seq[FileContentAtPath] = {
    for {
      fileName     <- paths
      relPath      <- Try(SourceFiles.toRelativePath(fileName, sourceDir)).toOption
      fileContents <- Try(IOUtils.readEntireFile(Paths.get(fileName))).toOption
    } yield FileContentAtPath(fileContents, relPath, fileName)
  }

  private def createBindingContext(environment: KotlinCoreEnvironment): Try[BindingContext] = {
    Try {
      logger.info("Running Kotlin compiler analysis...")
      val t0             = System.nanoTime()
      val analysisResult = KotlinToJVMBytecodeCompiler.INSTANCE.analyze(environment)
      val t1             = System.nanoTime()
      logger.info(s"Kotlin compiler analysis finished in `${(t1 - t0) / 1000000}` ms.")
      analysisResult.getBindingContext
    }
  }
}
