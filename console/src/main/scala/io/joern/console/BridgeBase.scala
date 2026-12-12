package io.joern.console

import io.joern.x2cpg.utils.JoernOptionParser
import io.shiftleft.codepropertygraph.generated.Languages
import io.shiftleft.semanticcpg.utils.FileUtil
import io.shiftleft.semanticcpg.utils.FileUtil.*
import org.apache.commons.text.StringEscapeUtils
import replpp.scripting.ScriptRunner

import java.nio.file.{Files, Path, Paths}
import scala.util.Try

case class Config(
  scriptFile: Option[Path] = None,
  command: Option[String] = None,
  params: Map[String, String] = Map.empty,
  predefFiles: Seq[Path] = Nil,
  runBefore: Seq[String] = Nil,
  runAfter: Seq[String] = Nil,
  additionalClasspathEntries: Seq[String] = Seq.empty,
  addPlugin: Option[String] = None,
  rmPlugin: Option[String] = None,
  pluginToRun: Option[String] = None,
  listPlugins: Boolean = false,
  src: Option[String] = None,
  language: Option[String] = None,
  overwrite: Boolean = false,
  store: Boolean = false,
  server: Boolean = false,
  serverHost: String = "localhost",
  serverPort: Int = 8080,
  serverAuthUsername: Option[String] = None,
  serverAuthPassword: Option[String] = None,
  serverAuthToken: Option[String] = None,
  serverNoAuth: Boolean = false,
  serverAllowedHosts: Seq[String] = Seq.empty,
  serverAllowedOrigins: Seq[String] = Seq.empty,
  nocolors: Boolean = false,
  cpgToLoad: Option[Path] = None,
  forInputPath: Option[String] = None,
  frontendArgs: Array[String] = Array.empty,
  verbose: Boolean = false,
  dependencies: Seq[String] = Seq.empty,
  resolvers: Seq[String] = Seq.empty,
  maxHeight: Option[Int] = None,
  scanMaxCallDepth: Option[Int] = None,
  scanScriptNames: Array[String] = Array.empty,
  scanTagNames: Array[String] = Array.empty,
  scalacOptions: Seq[String] = Config.DefaultScalacOptions
)

object Config {
  val DefaultScalacOptions: Seq[String] = Seq(
    "-Wconf:msg=Implicit parameters should be provided with a `using` clause:s"
  )
}

/** Base class for ReplBridge, split by topic into multiple self types.
  */
trait BridgeBase extends InteractiveShell with ScriptExecution with PluginHandling with ServerHandling {

  def applicationName: String

  /** @param env
    *   environment variables, used to look up the server auth token in [[ServerHandling.AuthTokenEnvVar]]
    */
  protected def parseConfig(args: Array[String], env: Map[String, String] = sys.env): Config = {
    val parser = new JoernOptionParser[Config](applicationName) {
      override def errorOnUnknownArgument = false

      note("Script execution")

      opt[Path]("script")
        .action((x, c) => c.copy(scriptFile = Some(x)))
        .text("path to script file: will execute and exit")

      opt[String]("param")
        .valueName("param1=value1")
        .unbounded()
        .optional()
        .action { (x, c) =>
          x.split("=", 2) match {
            case Array(key, value) => c.copy(params = c.params + (key -> value))
            case _                 => throw new IllegalArgumentException(s"unable to parse param input $x")
          }
        }
        .text("key/value pair for main function in script - may be passed multiple times")

      opt[Path]("import")
        .valueName("script1.sc")
        .unbounded()
        .optional()
        .action((x, c) => c.copy(predefFiles = c.predefFiles :+ x))
        .text("given source files will be compiled and added to classpath - this may be passed multiple times")

      opt[String]("runBefore")
        .valueName("'import Int.MaxValue'")
        .unbounded()
        .optional()
        .action((x, c) => c.copy(runBefore = c.runBefore ++ x.linesIterator.toIndexedSeq))
        .text("given code will be executed on startup - this may be passed multiple times")

      opt[String]("runAfter")
        .valueName("""println("bye!")""")
        .unbounded()
        .optional()
        .action((x, c) => c.copy(runAfter = c.runAfter :+ x))
        .text("given code will be executed on shutdown - this may be passed multiple times")

      opt[String]("classpathEntry")
        .valueName("path/to/classpath")
        .unbounded()
        .optional()
        .action((x, c) => c.copy(additionalClasspathEntries = c.additionalClasspathEntries :+ x))
        .text("additional classpath entries - may be passed multiple times")

      opt[String]('d', "dep")
        .valueName("com.michaelpollmeier:versionsort:1.0.7")
        .unbounded()
        .optional()
        .action((x, c) => c.copy(dependencies = c.dependencies :+ x))
        .text(
          "add artifacts (including transitive dependencies) for given maven coordinate to classpath - may be passed multiple times"
        )

      opt[String]('r', "repo")
        .valueName("https://repository.apache.org/content/groups/public/")
        .unbounded()
        .optional()
        .action((x, c) => c.copy(resolvers = c.resolvers :+ x))
        .text("additional repositories to resolve dependencies - may be passed multiple times")

      opt[String]("command")
        .action((x, c) => c.copy(command = Some(x)))
        .text("select one of multiple @main methods")

      note("Plugin Management")

      opt[String]("add-plugin")
        .action((x, c) => c.copy(addPlugin = Some(x)))
        .text("Plugin zip file to add to the installation")

      opt[String]("remove-plugin")
        .action((x, c) => c.copy(rmPlugin = Some(x)))
        .text("Name of plugin to remove from the installation")

      opt[Unit]("plugins")
        .action((_, c) => c.copy(listPlugins = true))
        .text("List available plugins and layer creators")

      opt[String]("run")
        .action((x, c) => c.copy(pluginToRun = Some(x)))
        .text("Run layer creator. Get a list via --plugins")

      opt[String]("src")
        .action((x, c) => c.copy(src = Some(x)))
        .text("Source code directory to run layer creator on")

      opt[String]("language")
        .action((x, c) => c.copy(language = Some(x)))
        .text("Language to use in CPG creation")

      opt[Unit]("overwrite")
        .action((_, c) => c.copy(overwrite = true))
        .text("Overwrite CPG if it already exists")

      opt[Unit]("store")
        .action((_, c) => c.copy(store = true))
        .text("Store graph changes made by layer creator")

      note("REST server mode")

      opt[Unit]("server")
        .action((_, c) => c.copy(server = true))
        .text("run as HTTP server")

      opt[String]("server-host")
        .action((x, c) => c.copy(serverHost = x))
        .text("Hostname on which to expose the CPGQL server")

      opt[Int]("server-port")
        .action((x, c) => c.copy(serverPort = x))
        .text("Port on which to expose the CPGQL server")

      opt[String]("server-auth-username")
        .action((x, c) => c.copy(serverAuthUsername = Option(x)))
        .text("Basic auth username for the CPGQL server")

      opt[String]("server-auth-password")
        .action((x, c) => c.copy(serverAuthPassword = Option(x)))
        .text(
          "Basic auth password for the CPGQL server - command line arguments are visible to other local users, " +
            "prefer --server-auth-token-file"
        )

      opt[Path]("server-auth-token-file")
        .validate(path => replpp.server.ServerSecurity.readTokenFile(path).map(_ => ()))
        .action((path, config) =>
          config.copy(serverAuthToken = replpp.server.ServerSecurity.readTokenFile(path).toOption)
        )
        .text(
          "File containing the auth token for the CPGQL server" +
            s" (alternatively: env var ${ServerHandling.AuthTokenEnvVar})." +
            " Clients send it as `Authorization: Bearer <token>` or as basic auth password." +
            " If no credentials are given, a random token is generated and printed at startup."
        )

      opt[Unit]("server-no-auth")
        .action((_, config) => config.copy(serverNoAuth = true))
        .text("Disable authentication - DANGEROUS: anyone who can reach the server can run arbitrary code")

      opt[String]("server-allowed-host")
        .unbounded()
        .action((host, config) => config.copy(serverAllowedHosts = config.serverAllowedHosts :+ host))
        .text(
          "Additional host name accepted in the Host header (loopback names and --server-host are always accepted)," +
            " '*' to accept any. May be given multiple times."
        )

      opt[String]("server-allowed-origin")
        .unbounded()
        .action((origin, config) => config.copy(serverAllowedOrigins = config.serverAllowedOrigins :+ origin))
        .text(
          "Browser origin (e.g. http://localhost:3000) allowed to send requests to the CPGQL server." +
            " By default, browser requests from other websites are refused. May be given multiple times."
        )

      checkConfig { config =>
        if (config.server) replpp.server.Config.validate(ServerHandling.serverConfig(config, replpp.Config()))
        else success
      }

      note("Misc")

      arg[java.nio.file.Path]("<cpg.bin>")
        .optional()
        .action((x, c) => c.copy(cpgToLoad = Some(x)))
        .text("CPG to load")

      opt[String]("for-input-path")
        .action((x, c) => c.copy(forInputPath = Some(x)))
        .text("Open CPG for given input path - overrides <cpg.bin>")

      opt[Unit]("nocolors")
        .action((_, c) => c.copy(nocolors = true))
        .text("turn off colors")

      opt[Unit]("verbose")
        .action((_, c) => c.copy(verbose = true))
        .text("enable verbose output (predef, resolved dependency jars, ...)")

      opt[Int]("maxHeight")
        .action((x, c) => c.copy(maxHeight = Some(x)))
        .text("Maximum number lines to print before output gets truncated (default: no limit)")

      opt[String]("scalacOption")
        .valueName("-Xfatal-warnings")
        .unbounded()
        .optional()
        .action((x, c) => c.copy(scalacOptions = c.scalacOptions :+ x))
        .text("additional scalac option passed to the underlying compiler - may be passed multiple times")

      help("help")
        .text("Print this help text")
    }

    val tokenFromEnv = env.get(ServerHandling.AuthTokenEnvVar).map(_.trim).filter(_.nonEmpty)
    // note: if config is really `None` an error message would have been displayed earlier
    parser.parse(args, Config(serverAuthToken = tokenFromEnv)).get
  }

  /** Entry point for Joern's integrated REPL and plugin manager */
  protected def run(config: Config): Unit = {
    if (config.listPlugins) {
      printPluginsAndLayerCreators(config)
    } else if (config.addPlugin.isDefined) {
      new PluginManager(InstallConfig().rootPath).add(config.addPlugin.get)
    } else if (config.rmPlugin.isDefined) {
      new PluginManager(InstallConfig().rootPath).rm(config.rmPlugin.get)
    } else if (config.scriptFile.isDefined) {
      val scriptReturn = runScript(config)
      if (scriptReturn.isFailure) {
        println(scriptReturn.failed.get.getMessage)
        System.exit(1)
      }
    } else if (config.server) {
      GlobalReporting.enable()
      startHttpServer(config)
    } else if (config.pluginToRun.isDefined) {
      runPlugin(config)
    } else {
      startInteractiveShell(config)
    }
  }

  /** code that is executed on startup */
  protected def runBeforeCode: Seq[String]

  private def escapeForWindows(s: String, isInteractive: Boolean, isServer: Boolean = false): String = {
    if (isServer) {
      s // no escaping for server mode
    } else if (!isInteractive && scala.util.Properties.isWin) {
      s.replace("\\", "\\\\").replace("\"", "\\\"")
    } else {
      s
    }
  }

  protected def buildRunBeforeCode(
    config: Config,
    isInteractive: Boolean = false,
    isServer: Boolean = false
  ): Seq[String] = {
    val builder = Seq.newBuilder[String]
    builder ++= runBeforeCode.map(code => escapeForWindows(code, isInteractive, isServer))
    config.cpgToLoad.foreach { cpgFile =>
      val path = escapeForWindows(cpgFile.toString, isInteractive)
      builder += s"""importCpg("$path")"""
    }
    config.forInputPath.foreach { name =>
      val path = escapeForWindows(name, isInteractive)
      builder += s"""openForInputPath("$path")""".stripMargin
    }
    builder ++= config.runBefore.map(code => escapeForWindows(code, isInteractive))

    if (config.pluginToRun.contains("scan")) {
      builder += "import io.joern.joerncli.Scan"
      builder += s"""Scan.defaultOpts.names = Array(${escapeForWindows(
          config.scanScriptNames.map(n => s""""$n"""").mkString(", "),
          isInteractive
        )})"""
      builder += s"""Scan.defaultOpts.tags = Array(${escapeForWindows(
          config.scanTagNames.map(n => s""""$n"""").mkString(", "),
          isInteractive
        )})"""
      builder += config.scanMaxCallDepth.map(d => s"Scan.defaultOpts.maxCallDepth = $d").getOrElse("")
    }
    builder.result()
  }

  protected def buildRunAfterCode(config: Config): Seq[String] =
    config.runAfter :+ runAfterCode

  protected def greeting: String

  protected def promptStr: String

  def runAfterCode: String = "workspace.projects.foreach(_.close)"
}

trait InteractiveShell { this: BridgeBase =>
  protected def startInteractiveShell(config: Config) = {
    replpp.InteractiveShell.run(
      replpp.Config(
        predefFiles = config.predefFiles,
        runBefore = buildRunBeforeCode(config, true),
        runAfter = buildRunAfterCode(config),
        nocolors = config.nocolors,
        verbose = config.verbose,
        classpathConfig = replpp.Config
          .ForClasspath(
            additionalClasspathEntries = config.additionalClasspathEntries,
            inheritClasspath = true,
            dependencies = config.dependencies,
            resolvers = config.resolvers
          ),
        greeting = Option(greeting),
        prompt = Option(promptStr),
        maxHeight = config.maxHeight,
        scalacOptions = config.scalacOptions
      )
    )
  }

}

trait ScriptExecution { this: BridgeBase =>

  def runScript(config: Config): Try[Unit] = {
    val scriptFile = config.scriptFile.getOrElse(throw new AssertionError("no script file configured"))
    if (!Files.exists(scriptFile)) {
      Try(throw new AssertionError(s"given script file `$scriptFile` does not exist"))
    } else {
      val scriptReturn = ScriptRunner.exec(
        replpp.Config(
          predefFiles = config.predefFiles,
          runBefore = buildRunBeforeCode(config),
          runAfter = buildRunAfterCode(config),
          scriptFile = Option(scriptFile),
          command = config.command,
          params = config.params,
          verbose = config.verbose,
          classpathConfig = replpp.Config
            .ForClasspath(
              inheritClasspath = true,
              // when running via `sbt test` the sbt launcher jar is part of `java.class.path`. It bundles older
              // scala library classes, which - depending on the (sorted) classpath order, e.g. on Windows - shadow
              // the real scala library in the forked script runner JVM (-> NoSuchMethodError)
              inheritClasspathExcludes = Seq("sbt-launch.*\\.jar"),
              dependencies = config.dependencies,
              resolvers = config.resolvers
            ),
          scalacOptions = config.scalacOptions
        )
      )
      if (config.verbose && scriptReturn.isFailure) {
        println(scriptReturn.failed.get.getMessage)
      }
      scriptReturn
    }
  }
}

trait PluginHandling { this: BridgeBase =>

  /** Print a summary of the available plugins and layer creators to the terminal.
    */
  protected def printPluginsAndLayerCreators(config: Config): Unit = {
    println("Installed plugins:")
    println("==================")
    new PluginManager(InstallConfig().rootPath).listPlugins().foreach(println)
    println("Available layer creators")
    println()
    withTemporaryScript(codeToListPlugins()) { file =>
      runScript(config.copy(scriptFile = Some(file))).get
    }
  }

  private def codeToListPlugins(): String = {
    """
      |println(run)
      |
      |""".stripMargin
  }

  /** Run plugin by generating a temporary script based on the given config and execute the script */
  protected def runPlugin(config: Config): Unit = {
    if (config.src.isEmpty) {
      println("You must supply a source directory with the --src flag")
      return
    }
    val code = loadOrCreateCpg(config, applicationName)
    withTemporaryScript(code) { file =>
      runScript(config.copy(scriptFile = Some(file))).get
    }
  }

  /** Create a command that loads an existing CPG or creates it, based on the given `config`.
    */
  private def loadOrCreateCpg(config: Config, productName: String): String = {

    val bundleName = config.pluginToRun.get
    val srcRaw     = Paths.get(config.src.get).absolutePathAsString
    val src        = StringEscapeUtils.escapeJava(srcRaw)
    val language   = languageFromConfig(config, src)

    val storeCode = if (config.store) { "save" }
    else { "" }
    val runDataflow = if (productName == "ocular") { "run.dataflow" }
    else { "run.ossdataflow" }
    val argsString = argsStringFromConfig(config)

    s"""
       | if (${config.overwrite} || !workspace.projectExists("$src")) {
       |   workspace.projects
       |   .filter(_.inputPath == "$src")
       |   .map(_.name).foreach(n => workspace.removeProject(n))
       |   importCode.$language("$src"$argsString)
       |   $runDataflow
       |   save
       | } else {
       |    println("Using existing CPG - Use `--overwrite` if this is not what you want")
       |    openForInputPath(\"$src\")
       | }
       | run.$bundleName
       | $storeCode
       |""".stripMargin

  }

  private def languageFromConfig(config: Config, src: String): String = {
    config.language.getOrElse(
      io.joern.console.cpgcreation
        .guessLanguage(src)
        .map {
          case Languages.C | Languages.NEWC => "c"
          case Languages.JAVA               => "jvm"
          case Languages.JAVASRC            => "java"
          case Languages.PYTHONSRC          => "python"
          case lang                         => lang.toLowerCase
        }
        .getOrElse("c")
    )
  }

  private def argsStringFromConfig(config: Config): String = {
    config.frontendArgs match {
      case Array() => ""
      case args    =>
        // Escaped as a Scala string literal, exactly as `src` is in loadOrCreateCpg above:
        // these values are interpolated into a generated source file, so an unescaped backslash
        // or quote yields an invalid literal and the script fails to compile rather than run.
        val quotedArgs = args.map { arg =>
          "\"" ++ StringEscapeUtils.escapeJava(arg) ++ "\""
        }
        val argsString = quotedArgs.mkString(", ")
        s", args=List($argsString)"
    }
  }

  private def withTemporaryScript(code: String)(f: Path => Unit): Unit = {
    FileUtil.usingTemporaryDirectory(applicationName + "-bundle") { dir =>
      val file = dir / "script.sc"
      Files.writeString(file, code)
      f(file)
    }
  }

}

trait ServerHandling { this: BridgeBase =>

  protected def startHttpServer(config: Config): Unit = {
    val baseConfig = replpp.Config(
      predefFiles = config.predefFiles,
      runBefore = buildRunBeforeCode(config, isServer = true),
      runAfter = buildRunAfterCode(config),
      verbose = true, // always print what's happening - helps debugging
      classpathConfig = replpp.Config
        .ForClasspath(inheritClasspath = true, dependencies = config.dependencies, resolvers = config.resolvers),
      scalacOptions = config.scalacOptions
    )

    replpp.server.ReplServer.startHttpServer(ServerHandling.serverConfig(config, baseConfig))
  }

}

object ServerHandling {
  val AuthTokenEnvVar = "JOERN_SERVER_AUTH_TOKEN"

  def serverConfig(config: Config, baseConfig: replpp.Config): replpp.server.Config = {
    replpp.server.Config(
      baseConfig,
      serverHost = config.serverHost,
      serverPort = config.serverPort,
      serverAuthUsername = config.serverAuthUsername,
      serverAuthPassword = config.serverAuthPassword,
      serverAuthToken = config.serverAuthToken,
      serverNoAuth = config.serverNoAuth,
      serverAllowedHosts = config.serverAllowedHosts,
      serverAllowedOrigins = config.serverAllowedOrigins,
      serverAuthTokenEnvVar = AuthTokenEnvVar
    )
  }
}
