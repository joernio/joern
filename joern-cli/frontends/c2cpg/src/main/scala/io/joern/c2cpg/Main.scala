package io.joern.c2cpg

import io.joern.c2cpg.Frontend.*
import io.joern.x2cpg.{SourceFiles, X2CpgConfig, X2CpgMain}
import scopt.OParser

final case class Config(
  includePaths: Seq[String] = Seq.empty,
  defines: Set[String] = Set.empty,
  includeComments: Boolean = false,
  logProblems: Boolean = false,
  logPreprocessor: Boolean = false,
  printIfDefsOnly: Boolean = false,
  includePathsAutoDiscovery: Boolean = false,
  includeBasenameFallback: Boolean = false,
  skipFunctionBodies: Boolean = false,
  withPreprocessedFiles: Boolean = false,
  compilationDatabaseFilename: Option[String] = None,
  override val genericConfig: X2CpgConfig.GenericConfig = X2CpgConfig.GenericConfig()
) extends X2CpgConfig[Config] {

  override def withGenericConfig(value: X2CpgConfig.GenericConfig): Config = copy(genericConfig = value)

  /** Include paths are searched in the order given; a repeated path keeps its first place. */
  def withIncludePaths(includePaths: Seq[String]): Config = {
    this.copy(includePaths = includePaths.distinct)
  }

  def withDefines(defines: Set[String]): Config = {
    this.copy(defines = defines)
  }

  def withIncludeComments(value: Boolean): Config = {
    this.copy(includeComments = value)
  }

  def withLogProblems(value: Boolean): Config = {
    this.copy(logProblems = value)
  }

  def withLogPreprocessor(value: Boolean): Config = {
    this.copy(logPreprocessor = value)
  }

  def withPrintIfDefsOnly(value: Boolean): Config = {
    this.copy(printIfDefsOnly = value)
  }

  def withIncludePathsAutoDiscovery(value: Boolean): Config = {
    this.copy(includePathsAutoDiscovery = value)
  }

  def withIncludeBasenameFallback(value: Boolean): Config = {
    this.copy(includeBasenameFallback = value)
  }

  def withSkipFunctionBodies(value: Boolean): Config = {
    this.copy(skipFunctionBodies = value)
  }

  def withPreprocessedFiles(value: Boolean): Config = {
    this.copy(withPreprocessedFiles = value)
  }

  def withCompilationDatabase(value: String): Config = {
    this.copy(compilationDatabaseFilename = Option(value))
  }
}

object Frontend {
  implicit val defaultConfig: Config = Config()

  val cmdLineParser: OParser[Unit, Config] = {
    val builder = OParser.builder[Config]
    import builder.*
    OParser.sequence(
      programName(classOf[C2Cpg].getSimpleName),
      opt[Unit]("include-comments")
        .text(s"includes all comments into the CPG")
        .action((_, c) => c.withIncludeComments(true)),
      opt[Unit]("log-problems")
        .text(s"enables logging of all parse problems while generating the CPG")
        .action((_, c) => c.withLogProblems(true)),
      opt[Unit]("log-preprocessor")
        .text(s"enables logging of all preprocessor statements while generating the CPG")
        .action((_, c) => c.withLogPreprocessor(true)),
      opt[Unit]("print-ifdef-only")
        .text(s"prints a comma-separated list of all preprocessor ifdef and if statements; does not create a CPG")
        .action((_, c) => c.withPrintIfDefsOnly(true)),
      opt[String]("include")
        .unbounded()
        .text("header include paths")
        .action((incl, config) => config.withIncludePaths(config.includePaths :+ incl)),
      opt[Unit]("no-include-auto-discovery")
        .text("disables auto discovery of system header include paths")
        .hidden(),
      opt[Unit]("with-include-auto-discovery")
        .text("enables auto discovery of system header include paths")
        .action((_, c) => c.withIncludePathsAutoDiscovery(true)),
      opt[Unit]("with-include-basename-fallback")
        .text("resolves missing includes by file name when no source-tree header matches the full include path")
        .action((_, config) => config.withIncludeBasenameFallback(true)),
      opt[Unit]("skip-function-bodies")
        .text("instructs the parser to skip function and method bodies.")
        .action((_, c) => c.withSkipFunctionBodies(true)),
      opt[Unit]("no-image-locations")
        // deprecated, won't be removed for now to avoid breaking existing scripts
        .hidden(),
      opt[Unit]("with-preprocessed-files")
        .text("includes *.i files and gives them priority over their unprocessed origin source files.")
        .action((_, c) => c.withPreprocessedFiles(true)),
      opt[String]("define")
        .unbounded()
        .text("define a name")
        .action((d, c) => c.withDefines(c.defines + d)),
      opt[String]("compilation-database")
        .text("""enables the processing of compilation database files (e.g., compile_commands.json).
            | This allows to automatically extract compiler options, source files, and other build information from the specified database
            | and ensuring consistency with the build configuration.
            | For a cmake based build such a file is generated with the environment variable CMAKE_EXPORT_COMPILE_COMMANDS being present.
            | Clang based build are supported e.g., with https://github.com/rizsotto/Bear
            | """.stripMargin)
        .action((d, c) => c.withCompilationDatabase(SourceFiles.toAbsolutePath(d, c.inputPath)))
    )
  }

}

object Main extends X2CpgMain(new C2Cpg(), cmdLineParser) {

  override def run(config: frontend.ConfigType): Unit = {
    config match {
      case c: Config if c.printIfDefsOnly => frontend.asInstanceOf[C2Cpg].printIfDefsOnly(c)
      case _                              => super.run(config)
    }
  }

}
