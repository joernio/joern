package io.joern.joerncli

import flatgraph.{Accessors, Edge, GNode}
import flatgraph.formats.ExportResult
import flatgraph.formats.dot.DotExporter
import flatgraph.formats.graphml.GraphMLExporter
import flatgraph.formats.graphson.GraphSONExporter
import flatgraph.formats.neo4jcsv.Neo4jCsvExporter
import io.joern.dataflowengineoss.DefaultSemantics
import io.joern.dataflowengineoss.layers.dataflows.*
import io.joern.dataflowengineoss.semanticsloader.{NoSemantics, Semantics}
import io.joern.joerncli.CpgBasedTool.exitIfInvalid
import io.joern.x2cpg.layers.*
import io.joern.x2cpg.utils.JoernOptionParser
import io.shiftleft.codepropertygraph.generated.Cpg
import io.shiftleft.codepropertygraph.generated.NodeTypes
import io.shiftleft.semanticcpg.language.*
import io.shiftleft.semanticcpg.layers.*

import java.nio.file.{Files, Path, Paths}
import java.util.Locale
import scala.collection.mutable
import scala.util.Using

object JoernExport {

  case class Config(
    cpgFileName: String = "cpg.bin",
    outDir: String = "out",
    repr: Representation = Representation.Cpg14,
    format: Format = Format.Dot
  )

  /** Choose from either a subset of the graph, or the entire graph (all).
    */
  enum Representation {
    case Ast, Cfg, Ddg, Cdg, Pdg, Cpg14, Cpg, All
  }

  object Representation {
    lazy val byNameLowercase: Map[String, Representation] =
      values.map { value =>
        value.toString.toLowerCase -> value
      }.toMap

    def withNameIgnoreCase(s: String): Representation =
      byNameLowercase.getOrElse(s, throw new NoSuchElementException(s"No value found for '$s'"))
  }

  enum Format {
    case Dot, Neo4jCsv, Graphml, Graphson
  }

  object Format {
    lazy val byNameLowercase: Map[String, Format] =
      values.map { value =>
        value.toString.toLowerCase -> value
      }.toMap

    def withNameIgnoreCase(s: String): Format =
      byNameLowercase.getOrElse(s, throw new NoSuchElementException(s"No value found for '$s'"))
  }

  def main(args: Array[String]): Unit = {
    parseConfig(args).foreach { config =>
      val outDir = config.outDir
      exitIfInvalid(outDir, config.cpgFileName)
      val outDirPath = Paths.get(outDir)

      Using.resource(CpgBasedTool.loadFromFile(config.cpgFileName)) { cpg =>
        Files.createDirectory(outDirPath)
        exportCpg(cpg, config.repr, config.format, outDirPath.toAbsolutePath)
      }
    }
  }

  /** Describes why the given combination can not be exported, or `None` if it is supported. The flatgraph based formats
    * can only export the entire graph or the graph split by method; only dot supports all representations.
    */
  private[joerncli] def unsupportedCombination(repr: Representation, format: Format): Option[String] = {
    val supportedReprs = format match {
      case Format.Dot => Representation.values.toSeq
      case _          => Seq(Representation.All, Representation.Cpg)
    }
    Option.when(!supportedReprs.contains(repr)) {
      s"repr=${repr.toString.toLowerCase} is not supported for format=${format.toString.toLowerCase} " +
        s"(supported: ${supportedReprs.map(_.toString.toLowerCase).sorted.mkString(", ")})"
    }
  }

  /** Checks the config for problems that can be detected before touching the file system. */
  private[joerncli] def validate(config: Config): Either[String, Unit] =
    unsupportedCombination(config.repr, config.format).toLeft(())

  private def parseConfig(args: Array[String]): Option[Config] = {
    new JoernOptionParser[Config](
      "joern-export",
      "Dump intermediate graph representations (or entire graph) of code in a given export format"
    ) {
      help("help")
      arg[String]("cpg")
        .text("input CPG file name - defaults to `cpg.bin`")
        .optional()
        .action((x, c) => c.copy(cpgFileName = x))
      opt[String]('o', "out")
        .text("output directory - will be created and must not yet exist")
        .action((x, c) => c.copy(outDir = x))
      opt[String]("repr")
        .text(
          s"representation to extract: [${Representation.values.toSeq.map(_.toString.toLowerCase).sorted.mkString("|")}] - defaults to `${Representation.Cpg14}`"
        )
        .action((x, c) => c.copy(repr = Representation.withNameIgnoreCase(x)))
      opt[String]("format")
        .action((x, c) => c.copy(format = Format.withNameIgnoreCase(x)))
        .text(
          s"export format, one of [${Format.values.toSeq.map(_.toString.toLowerCase).sorted.mkString("|")}] - defaults to `${Format.Dot}`. Formats other than dot only support representations `all` and `cpg`"
        )
      checkConfig(validate)
    }.parse(args, Config())
  }

  def exportCpg(cpg: Cpg, representation: Representation, format: Format, outDir: Path): Unit = {
    implicit val semantics: Semantics = DefaultSemantics()
    if (semantics == NoSemantics) {
      System.err.println("Warning: semantics are empty.")
    }

    CpgBasedTool.addDataFlowOverlayIfNonExistent(cpg)
    val context = new LayerCreatorContext(cpg)

    format match {
      case Format.Dot if representation == Representation.All || representation == Representation.Cpg =>
        exportWithFlatgraphFormat(cpg, representation, outDir, DotExporter)
      case Format.Dot =>
        exportDot(representation, outDir, context)
      case Format.Neo4jCsv =>
        exportWithFlatgraphFormat(cpg, representation, outDir, Neo4jCsvExporter)
      case Format.Graphml =>
        exportWithFlatgraphFormat(cpg, representation, outDir, GraphMLExporter)
      case Format.Graphson =>
        exportWithFlatgraphFormat(cpg, representation, outDir, GraphSONExporter)
    }
  }

  private def exportDot(repr: Representation, outDir: Path, context: LayerCreatorContext): Unit = {
    val outDirStr = outDir.toString
    import Representation._
    repr match {
      case Ast   => new DumpAst(AstDumpOptions(outDirStr)).create(context)
      case Cfg   => new DumpCfg(CfgDumpOptions(outDirStr)).create(context)
      case Ddg   => new DumpDdg(DdgDumpOptions(outDirStr)).create(context)
      case Cdg   => new DumpCdg(CdgDumpOptions(outDirStr)).create(context)
      case Pdg   => new DumpPdg(PdgDumpOptions(outDirStr)).create(context)
      case Cpg14 => new DumpCpg14(Cpg14DumpOptions(outDirStr)).create(context)
      case _     => throw new NotImplementedError(s"repr=$repr not yet supported for this format")
    }
  }

  private def exportWithFlatgraphFormat(
    cpg: Cpg,
    repr: Representation,
    outDir: Path,
    exporter: flatgraph.formats.Exporter
  ): Unit = {
    val ExportResult(nodeCount, edgeCount, _, additionalInfo) = repr match {
      case Representation.All =>
        exporter.runExport(cpg.graph, outDir)
      case Representation.Cpg if cpg.graph.nodeCount(NodeTypes.METHOD) == 0 =>
        emptyExportResult
      case Representation.Cpg =>
        val usedPaths = mutable.Set.empty[Path]
        splitByMethod(cpg)
          .map { case subGraph @ MethodSubGraph(methodName, methodFilename, nodes) =>
            val relativeFilename =
              sanitizedFileName(methodName, methodFilename, exporter.defaultFileExtension, usedPaths)
            val outFileName = outDir.resolve(relativeFilename)
            Files.createDirectories(outFileName)
            exporter.runExport(cpg.graph.schema, nodes, subGraph.edges, outFileName)
          }
          .reduce(plus)
      case _ =>
        throw new NotImplementedError(s"repr=$repr not yet supported for this format")
    }

    println(s"exported $nodeCount nodes, $edgeCount edges into $outDir")
    additionalInfo.foreach(println)
  }

  /** for each method in the cpg: recursively traverse all AST edges to get the subgraph of nodes within this method add
    * the method and this subgraph to the export add all edges between all of these nodes to the export
    */
  private def splitByMethod(cpg: Cpg): Iterator[MethodSubGraph] = {
    cpg.method.map { method =>
      MethodSubGraph(methodName = method.name, methodFilename = method.filename, nodes = method.ast.toSet)
    }
  }

  /** Relative output path (below the export directory) for the given method.
    *
    * On Windows, paths must stay short, so only the method name is used. On other platforms, the file name of the
    * method is used as directory, with separators of any platform normalized, drive letters and `..` segments removed
    * and absolute paths moved below `_root_`, so we never write outside of the output directory.
    *
    * The result is unique among all `usedPaths`, regardless of platform: methods with the same name get one more `_`
    * suffix each. Uniqueness is checked case-insensitively, since the file system might be.
    *
    * @param usedPaths
    *   state to ensure we don't override output files for identical method names
    * @param isWindows
    *   selects the Windows specific layout; exposed so it can be tested on any platform
    */
  private[joerncli] def sanitizedFileName(
    methodName: String,
    methodFilename: String,
    fileExtension: String,
    usedPaths: mutable.Set[Path],
    isWindows: Boolean = scala.util.Properties.isWin
  ): Path = {
    val sanitizedMethodName = methodName.replaceAll("[^a-zA-Z0-9-_\\.]", "_")
    val directory           = if (isWindows) Paths.get("") else sanitizedDirectory(methodFilename)
    Iterator
      .iterate(sanitizedMethodName)(_ + "_")
      .map(name => directory.resolve(s"$name.$fileExtension"))
      .find(candidate => usedPaths.add(Paths.get(candidate.toString.toLowerCase(Locale.ROOT))))
      .get
  }

  private def sanitizedDirectory(methodFilename: String): Path = {
    val isAbsolute = methodFilename.startsWith("/") || methodFilename.startsWith("\\")
    val segments   = methodFilename
      .replace('\\', '/')
      .replace(':', '_')
      .split('/')
      .filterNot(segment => segment.isEmpty || segment == "." || segment == "..")
      .toSeq
    val parts = if (isAbsolute) "_root_" +: segments else segments
    parts match {
      case Seq()            => Paths.get("_root_")
      case Seq(head, tail*) => Paths.get(head, tail*)
    }
  }

  private def plus(resultA: ExportResult, resultB: ExportResult): ExportResult = {
    ExportResult(
      nodeCount = resultA.nodeCount + resultB.nodeCount,
      edgeCount = resultA.edgeCount + resultB.edgeCount,
      files = resultA.files ++ resultB.files,
      additionalInfo = resultA.additionalInfo
    )
  }

  private def emptyExportResult = ExportResult(0, 0, Seq.empty, Option("Empty CPG"))

  case class MethodSubGraph(methodName: String, methodFilename: String, nodes: Set[GNode]) {
    def edges: Set[Edge] = {
      for {
        node <- nodes
        edge <- Accessors.getEdgesOut(node)
        if nodes.contains(edge.dst)
      } yield edge
    }
  }
}
