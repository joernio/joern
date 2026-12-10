package io.joern.joerncli

import io.joern.x2cpg.utils.JoernOptionParser
import io.shiftleft.codepropertygraph.generated.Cpg
import io.shiftleft.codepropertygraph.generated.PropertyNames
import io.shiftleft.codepropertygraph.generated.nodes.{AstNode, Method}
import io.shiftleft.semanticcpg.language.*
import io.shiftleft.semanticcpg.utils.JsonRenderer

import java.io.PrintStream
import java.nio.file.{Files, Paths}
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.hashing.MurmurHash3

class BagOfPropertiesForNodes extends EmbeddingGenerator[AstNode, (String, String)] {
  override def structureToString(pair: (String, String)): String            = pair._1 + ":" + pair._2
  override def extractObjects(cpg: Cpg): Iterator[AstNode]                  = cpg.astNode
  override def enumerateSubStructures(obj: AstNode): List[(String, String)] = {
    val relevantFieldTypes = Set(PropertyNames.Name, PropertyNames.FullName, PropertyNames.Code)
    val relevantFields     = obj.propertiesMap
      .entrySet()
      .asScala
      .toList
      .filter { e => relevantFieldTypes.contains(e.getKey) }
      .sortBy(_.getKey)
      .map { e =>
        (e.getKey, e.getValue.toString)
      }
    List(("id", obj.id().toString)) ++ relevantFields ++ List(("label", obj.label))
  }

  override def objectToString(node: AstNode): String = node.id().toString
  override def hash(label: String): String           = label

  override def vectorToString(vector: Map[(String, String), Double]): String = {
    ujson.write(vector.keys.map { case (k, v) => (k, ujson.Str(v)) })
  }

}

class BagOfAPISymbolsForMethods extends EmbeddingGenerator[Method, AstNode] {
  override def extractObjects(cpg: Cpg): Iterator[Method]            = cpg.method
  override def enumerateSubStructures(method: Method): List[AstNode] = method.ast.l
  override def structureToString(astNode: AstNode): String           = astNode.code
  override def objectToString(method: Method): String                = method.fullName
}

object EmbeddingGenerator {
  type SparseVectorWithExplicitFeature[S] = Map[String, (Double, S)]
  type SparseVector                       = Map[Int, Double]
}

/** Creates an embedding from a code property graph by following three steps: (1) Objects are extracted from the graph,
  * each of which is ultimately to be mapped to one vector (2) For each object, enumerate its sub structures. (3) Employ
  * feature hashing to associate each sub structure with a dimension. See "Pattern-based Vulnerability Discovery -
  * Chapter 3"
  *
  * T: Object type S: Sub structure type
  */
trait EmbeddingGenerator[T, S] {
  import EmbeddingGenerator.*

  case class Embedding(data: () => Iterator[(T, SparseVectorWithExplicitFeature[S])]) {
    lazy val dimToStructure: Map[String, S] = {
      val m = mutable.HashMap[String, S]()
      data().foreach { case (_, vector) =>
        vector.foreach { case (hash, (_, structure)) =>
          m.put(hash, structure)
        }
      }
      m.toMap
    }

    lazy val structureToDim: Map[S, String] = for ((k, v) <- dimToStructure) yield (v, k)

    def objects: Iterator[String] = data().map { case (obj, _) => objectToString(obj) }

    def vectors: Iterator[Map[S, Double]] = data().map { case (_, vector) =>
      vector.map { case (_, (v, structure)) => structure -> v }
    }

  }

  /** Extract a sequence of (object, vector) pairs from a cpg.
    */
  def embed(cpg: Cpg): Embedding = {
    Embedding({ () =>
      extractObjects(cpg)
        .map { obj =>
          val substructures = enumerateSubStructures(obj)
          obj -> vectorize(substructures)
        }
    })
  }

  private def vectorize(substructures: List[S]): Map[String, (Double, S)] = {
    substructures
      .groupBy(x => structureToString(x))
      .view
      .map { case (_, l) =>
        val v = l.size
        hash(structureToString(l.head)) -> (v.toDouble, l.head)
      }
      .toMap
  }

  def hash(label: String): String = MurmurHash3.stringHash(label).toString

  def structureToString(s: S): String

  /** A function that creates a sequence of objects from a CPG
    */
  def extractObjects(cpg: Cpg): Iterator[T]

  /** A function that, for a given object, extracts its sub structures
    */
  def enumerateSubStructures(obj: T): List[S]

  def objectToString(t: T): String

  def vectorToString(vector: Map[S, Double]): String = defaultToString(vector)

  def defaultToString[M](value: M): String = ujson.write(JoernVectors.jsonRenderer.render(value))

}

object JoernVectors {

  private[joerncli] val jsonRenderer = new JsonRenderer()

  /** @param outFile
    *   the file to write the JSON document to. If empty, it is written to stdout.
    */
  case class Config(cpgFileName: String = "cpg.bin", outFile: Option[String] = None, dimToFeature: Boolean = false)

  def main(args: Array[String]): Unit = {
    parseConfig(args).foreach { config =>
      validate(config).left.foreach(CpgBasedTool.exitWithError)
      run(config)
    }
  }

  /** Checks the config for problems that can be detected before reading the CPG or touching the output file. */
  private[joerncli] def validate(config: Config): Either[String, Unit] = {
    if (Files.notExists(Paths.get(config.cpgFileName)))
      Left(s"CPG at ${config.cpgFileName} does not exist.")
    else
      CpgBasedTool.validateOutFile(config.outFile)
  }

  /** Computes the vectors for the CPG in `config.cpgFileName` and writes them as JSON to `config.outFile`, or to stdout
    * if no output file is configured.
    */
  private[joerncli] def run(config: Config): Unit = {
    Using.resource(CpgBasedTool.loadFromFile(config.cpgFileName)) { cpg =>
      CpgBasedTool.withOutput(config.outFile)(out => writeVectors(cpg, config.dimToFeature, out))
    }
  }

  private def writeVectors(cpg: Cpg, dimToFeature: Boolean, out: PrintStream): Unit = {
    val generator = new BagOfPropertiesForNodes()
    val embedding = generator.embed(cpg)
    out.println("{")
    out.println("\"objects\":")
    traversalToJson(embedding.objects, generator.defaultToString, out)
    if (dimToFeature) {
      out.println(",\"dimToFeature\": ")
      out.println(generator.defaultToString(embedding.dimToStructure))
    }
    out.println(",\"vectors\":")
    traversalToJson(embedding.vectors, generator.vectorToString, out)
    out.println(",\"edges\":")
    traversalToJson(
      cpg.graph.allEdges.map { edge =>
        Map("src" -> edge.src.id, "dst" -> edge.dst.id, "label" -> edge.label)
      },
      generator.defaultToString,
      out
    )
    out.println("}")
  }

  private def parseConfig(args: Array[String]): Option[Config] =
    new JoernOptionParser[Config]("joern-vectors", "Extract vector representations of code from CPG") {
      help("help")
      arg[String]("cpg")
        .text("input CPG file name - defaults to `cpg.bin`")
        .optional()
        .action((x, c) => c.copy(cpgFileName = x))
      opt[String]('o', "out")
        .text("output file - must not yet exist, parent directories are created. Defaults to stdout")
        .action((file, config) => config.copy(outFile = Some(file)))
      opt[Unit]("features")
        .text("Provide map from dimensions to features")
        .action((_, c) => c.copy(dimToFeature = true))
    }.parse(args, Config())

  private def traversalToJson[X](trav: Iterator[X], vectorToString: X => String, out: PrintStream): Unit = {
    out.println("[")
    trav.nextOption().foreach { vector => out.print(vectorToString(vector)) }
    trav.foreach { vector => out.print(",\n" + vectorToString(vector)) }
    out.println("]")
  }

}
