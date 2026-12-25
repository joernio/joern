package io.joern.c2cpg.parser

import org.eclipse.cdt.core.dom.ast.IASTNode.CopyStyle
import org.eclipse.cdt.core.dom.ast.{
  ASTNodeProperty,
  ASTVisitor,
  IASTCompoundStatement,
  IASTExpression,
  IASTNode,
  IASTStatement
}
import org.eclipse.cdt.internal.core.dom.parser.{ASTAttributeOwner, IASTAmbiguityParent}

private[c2cpg] object SehStatement {
  val Try     = "__try"
  val Except  = "__except"
  val Finally = "__finally"

  private val PartOfStatement = new ASTNodeProperty("SehStatement.PartOfStatement - part of a __try statement")
}

/** Structured exception handling, a Microsoft extension of C and C++. CDT has no nodes for it.
  *
  * @see
  *   https://learn.microsoft.com/en-us/cpp/cpp/structured-exception-handling-c-cpp
  */
private[c2cpg] sealed abstract class SehStatement
    extends ASTAttributeOwner
    with IASTStatement
    with IASTAmbiguityParent {

  /** The child nodes in source order. */
  protected def parts: Seq[IASTNode]

  protected def adopt(part: IASTNode): Unit = {
    part.setParent(this)
    part.setPropertyInParent(SehStatement.PartOfStatement)
  }

  override def accept(visitor: ASTVisitor): Boolean = {
    val decision = if (visitor.shouldVisitStatements) visitor.visit(this) else ASTVisitor.PROCESS_CONTINUE
    decision match {
      case ASTVisitor.PROCESS_ABORT => false
      case ASTVisitor.PROCESS_SKIP  => true
      case _                        =>
        acceptByAttributeSpecifiers(visitor) && parts.forall(_.accept(visitor)) &&
        !(visitor.shouldVisitStatements && visitor.leave(this) == ASTVisitor.PROCESS_ABORT)
    }
  }

  override def replace(child: IASTNode, other: IASTNode): Unit = super[ASTAttributeOwner].replace(child, other)
}

/** `__try { body }` with the `__except` or `__finally` that follows it.
  *
  * @param handler
  *   missing only in code that is not valid
  */
private[c2cpg] final class SehTryStatement(val body: IASTCompoundStatement, val handler: Option[SehHandler])
    extends SehStatement {

  parts.foreach(adopt)

  override protected def parts: Seq[IASTNode] = body +: handler.toSeq

  override def copy(): SehTryStatement = copy(CopyStyle.withoutLocations)

  override def copy(style: CopyStyle): SehTryStatement =
    copy(new SehTryStatement(body.copy(style), handler.map(_.copy(style))), style)
}

/** `__except (filter) { body }`, or `__finally { body }`, which has no filter. */
private[c2cpg] final class SehHandler(filterExpression: Option[IASTExpression], val body: IASTCompoundStatement)
    extends SehStatement {

  private var currentFilter: Option[IASTExpression] = filterExpression

  parts.foreach(adopt)

  def filter: Option[IASTExpression] = currentFilter

  override protected def parts: Seq[IASTNode] = currentFilter.toSeq :+ body

  override def replace(child: IASTNode, other: IASTNode): Unit = {
    other match {
      case expression: IASTExpression if currentFilter.exists(_ eq child) =>
        adopt(expression)
        currentFilter = Option(expression)
      case _ => super.replace(child, other)
    }
  }

  override def copy(): SehHandler = copy(CopyStyle.withoutLocations)

  override def copy(style: CopyStyle): SehHandler =
    copy(new SehHandler(currentFilter.map(_.copy(style)), body.copy(style)), style)
}
