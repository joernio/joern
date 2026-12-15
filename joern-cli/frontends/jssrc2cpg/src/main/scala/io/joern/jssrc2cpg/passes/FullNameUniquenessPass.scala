package io.joern.jssrc2cpg.passes

import io.joern.x2cpg.frontendspecific.jssrc2cpg.Defines
import io.shiftleft.codepropertygraph.generated.Cpg
import io.shiftleft.codepropertygraph.generated.PropertyNames
import io.shiftleft.codepropertygraph.generated.nodes.TypeDecl
import io.shiftleft.passes.CpgPass
import io.shiftleft.semanticcpg.language.*
import org.slf4j.LoggerFactory

/** Ensures that type decl fullNames are unique across the CPG.
  *
  * In TypeScript, types and values live in separate namespaces. An interface or type alias may share its name with a
  * function, class or enum, and interfaces with the same name merge. The AST creation derives the TYPE_DECL fullName
  * from the declaration's name and scope only, so all of these end up with the same fullName.
  *
  * Declarations that also exist as a runtime value (functions, classes, enums) keep their fullName, as it is shared
  * with the corresponding METHOD and referenced by calls and type recovery. All other duplicates get a
  * [[Defines.DuplicateSuffix]] and a running index appended, ordered by their location.
  */
class FullNameUniquenessPass(cpg: Cpg) extends CpgPass(cpg) {

  private val logger = LoggerFactory.getLogger(classOf[FullNameUniquenessPass])

  override def run(dstGraph: DiffGraphBuilder): Unit = {
    cpg.typeDecl
      .groupBy(_.fullName)
      .filter(_._2.size > 1)
      .toSeq
      .sortBy(_._1)
      .foreach { case (fullName, typeDecls) =>
        logger.debug(s"Found ${typeDecls.size} duplicate TYPE_DECL fullNames for '$fullName'")
        typeDecls.sortBy(locationKey).tail.zipWithIndex.foreach { case (typeDecl, index) =>
          dstGraph.setNodeProperty(typeDecl, PropertyNames.FullName, s"$fullName${Defines.DuplicateSuffix}$index")
        }
      }
  }

  private def isValueDecl(typeDecl: TypeDecl): Boolean = {
    typeDecl._bindsOut.hasNext || typeDecl.code.startsWith("class ") || typeDecl.code.startsWith("enum ")
  }

  private def locationKey(typeDecl: TypeDecl): (Int, String, Int, Int) = {
    (
      if (isValueDecl(typeDecl)) 0 else 1,
      typeDecl.filename,
      typeDecl.lineNumber.getOrElse(-1),
      typeDecl.columnNumber.getOrElse(-1)
    )
  }
}
