package io.joern.joerncli

import io.joern.dataflowengineoss.layers.dataflows.{OssDataFlow, OssDataFlowOptions}
import io.joern.dataflowengineoss.semanticsloader.Semantics
import io.joern.x2cpg.X2Cpg
import io.joern.x2cpg.layers.Base
import io.shiftleft.codepropertygraph.generated.Cpg
import io.shiftleft.semanticcpg.layers.LayerCreatorContext
import io.shiftleft.semanticcpg.language.*
import io.shiftleft.codepropertygraph.cpgloading.CpgLoader

import java.io.{BufferedOutputStream, PrintStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Paths}
import scala.util.Using

object CpgBasedTool {

  def loadFromFile(filename: String): Cpg =
    CpgLoader.load(filename)

  /** Load code property graph from overflowDB
    *
    * @param filename
    *   name of the file that stores the CPG
    */
  @deprecated("use `loadFromFile` instead", "joern v3")
  def loadFromOdb(filename: String): Cpg =
    loadFromFile(filename)

  /** Add the default overlays and the data flow layer to the CPG if they do not exist yet.
    *
    * The data flow layer depends on the default overlays: `MethodRefLinker`, which is part of the call graph overlay,
    * creates the mandatory `METHOD_REF -REF-> METHOD` edges that `ReachingDefPass` dereferences. A CPG written by a
    * language frontend CLI has no overlays applied at all, so they are applied here first - otherwise every
    * `METHOD_REF` is left without its `REF` edge and the data flow pass fails.
    *
    * This mirrors `JoernSlice.checkAndApplyOverlays`.
    */
  def addDataFlowOverlayIfNonExistent(cpg: Cpg)(implicit s: Semantics): Unit = {
    if (!cpg.metaData.overlays.contains(Base.overlayName)) {
      System.err.println("CPG does not have default overlays. Applying.")
      X2Cpg.applyDefaultOverlays(cpg)
    }
    if (!cpg.metaData.overlays.exists(_ == OssDataFlow.overlayName)) {
      System.err.println("CPG does not have dataflow overlay. Calculating.")
      val opts    = new OssDataFlowOptions()
      val context = new LayerCreatorContext(cpg)
      new OssDataFlow(opts).run(context)
    }
  }

  /** Create an informational string for the user that informs of a successfully generated CPG.
    */
  def newCpgCreatedString(path: String): String = {
    val absolutePath = Paths.get(path).toAbsolutePath
    s"Successfully wrote graph to: $absolutePath\n" +
      s"To load the graph, type `joern $absolutePath`"
  }

  val ARGS_DELIMITER = "--frontend-args"

  /** Splits arguments at the ARGS_DELIMITER into arguments for the tool and arguments for the language frontend.
    */
  def splitArgs(args: Array[String]): (List[String], List[String]) = {
    args.indexOf(ARGS_DELIMITER) match {
      case -1       => (args.toList, Nil)
      case splitIdx =>
        val (parseOpts, frontendOpts) = args.toList.splitAt(splitIdx)
        (parseOpts, frontendOpts.tail) // Take the tail to ignore the delimiter
    }
  }

  def exitIfInvalid(outDir: String, cpgFileName: String): Unit = {
    if (Files.exists(Paths.get(outDir)))
      exitWithError(s"Output directory `$outDir` already exists.")
    if (Files.notExists(Paths.get(cpgFileName)))
      exitWithError(s"CPG at $cpgFileName does not exist.")
  }

  /** Checks that the optional `--out` file of a tool is usable: it must not exist yet, so nothing is overwritten. */
  def validateOutFile(outFile: Option[String]): Either[String, Unit] =
    outFile match {
      case Some(file) if Files.exists(Paths.get(file)) => Left(s"Output file `$file` already exists.")
      case _                                           => Right(())
    }

  /** Runs `write` with a stream for the tool output: the file `outFile`, whose parent directories are created, or
    * stdout if there is no `outFile`. The file is closed afterwards while stdout is left open.
    */
  def withOutput[T](outFile: Option[String])(write: PrintStream => T): T =
    outFile match {
      case Some(file) =>
        val outPath = Paths.get(file).toAbsolutePath
        Files.createDirectories(outPath.getParent)
        Using.resource(new PrintStream(new BufferedOutputStream(Files.newOutputStream(outPath)), false, UTF_8))(write)
      case None =>
        val result = write(Console.out)
        Console.out.flush()
        result
    }

  def exitWithError(msg: String): Unit = {
    System.err.println(s"error: $msg")
    System.exit(1)
  }

}
