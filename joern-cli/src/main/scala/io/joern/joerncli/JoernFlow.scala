package io.joern.joerncli

import io.joern.dataflowengineoss.DefaultSemantics
import io.joern.dataflowengineoss.language.*
import io.joern.dataflowengineoss.queryengine.{EngineConfig, EngineContext}
import io.joern.dataflowengineoss.semanticsloader.Semantics
import io.joern.x2cpg.utils.JoernOptionParser
import io.shiftleft.codepropertygraph.generated.Cpg
import io.shiftleft.codepropertygraph.generated.nodes.MethodParameterIn
import io.shiftleft.semanticcpg.language.*

import java.nio.file.{Files, Paths}

case class FlowConfig(
  cpgFileName: String = "cpg.bin",
  verbose: Boolean = false,
  srcRegex: String = ".*",
  dstRegex: String = ".*",
  srcParam: Option[Int] = None,
  dstParam: Option[Int] = None,
  depth: Int = 1,
  outFile: Option[String] = None
)

object JoernFlow {
  def main(args: Array[String]): Unit = {
    parseConfig(args).foreach { config =>
      validate(config).left.foreach(CpgBasedTool.exitWithError)
      run(config)
    }
  }

  /** Checks the config for problems that can be detected before reading the CPG or touching the output file. */
  private[joerncli] def validate(config: FlowConfig): Either[String, Unit] = {
    if (Files.notExists(Paths.get(config.cpgFileName)))
      Left(s"CPG at ${config.cpgFileName} does not exist.")
    else
      CpgBasedTool.validateOutFile(config.outFile)
  }

  /** Loads the CPG, applies the default and data flow overlays if they are missing, and prints the flows between the
    * configured sources and sinks to `config.outFile`, or to stdout if no output file is configured. Debug output
    * enabled by `config.verbose` always goes to stdout.
    */
  private[joerncli] def run(config: FlowConfig): Unit = {
    debugOut(config, "Loading graph... ")
    val cpg = CpgBasedTool.loadFromFile(config.cpgFileName)
    debugOut(config, "[DONE]\n")

    CpgBasedTool.addDataFlowOverlayIfNonExistent(cpg)(DefaultSemantics())
    writeFlows(cpg, config)

    debugOut(config, "Closing graph... ")
    cpg.close()
    debugOut(config, "[DONE]\n")
  }

  private def writeFlows(cpg: Cpg, config: FlowConfig): Unit = {
    implicit val resolver: ICallResolver = NoResolve
    val sources                          = params(cpg, config.srcRegex, config.srcParam)
    val sinks                            = params(cpg, config.dstRegex, config.dstParam)

    debugOut(config, s"Number of sources: ${sources.size}\n")
    debugOut(config, s"Number of sinks: ${sinks.size}\n")

    implicit val semantics: Semantics = DefaultSemantics()
    val engineConfig                  = EngineConfig(config.depth)
    debugOut(config, s"Analysis depth: ${engineConfig.maxCallDepth}\n")
    implicit val context: EngineContext = EngineContext(semantics, engineConfig)

    debugOut(config, "Determining flows...")
    CpgBasedTool.withOutput(config.outFile) { out =>
      sinks.foreach { sink =>
        List(sink).reachableByFlows(sources.iterator).p.foreach(out.println)
      }
    }
    debugOut(config, "[DONE]")
  }

  private def debugOut(config: FlowConfig, msg: String): Unit = {
    if (config.verbose) {
      print(msg)
    }
  }

  private[joerncli] def parseConfig(args: Array[String]): Option[FlowConfig] = {
    new JoernOptionParser[FlowConfig]("joern-flow", "Find flows") {
      help("help")

      arg[String]("src")
        .text("source regex")
        .action((x, c) => c.copy(srcRegex = x))

      arg[String]("dst")
        .text("destination regex")
        .action((x, c) => c.copy(dstRegex = x))

      arg[String]("cpg")
        .text("CPG file name ('cpg.bin' by default)")
        .optional()
        .action((x, c) => c.copy(cpgFileName = x))

      opt[Int]("src-param")
        .text("Source parameter")
        .optional()
        .action((param, config) => config.copy(srcParam = Some(param)))

      opt[Int]("dst-param")
        .text("Destination parameter")
        .optional()
        .action((x, c) => c.copy(dstParam = Some(x)))

      opt[Int]("depth")
        .text("Analysis depth (number of calls to expand)")
        .optional()
        .action((x, c) => c.copy(depth = x))

      opt[String]('o', "out")
        .text("output file - must not yet exist, parent directories are created. Defaults to stdout")
        .optional()
        .action((file, config) => config.copy(outFile = Some(file)))

      opt[Unit]("verbose")
        .text("Print debug information")
        .optional()
        .action((_, c) => c.copy(verbose = true))
    }
  }.parse(args, FlowConfig())

  private def params(cpg: Cpg, methodNameRegex: String, paramIndex: Option[Int]): List[MethodParameterIn] = {
    cpg
      .method(methodNameRegex)
      .parameter
      .filter { p =>
        paramIndex.isEmpty || paramIndex.contains(p.order)
      }
      .l
  }

}
