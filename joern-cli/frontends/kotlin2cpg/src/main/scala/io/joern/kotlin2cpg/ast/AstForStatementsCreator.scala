package io.joern.kotlin2cpg.ast

import io.joern.kotlin2cpg.Constants
import io.joern.kotlin2cpg.types.TypeConstants
import io.joern.x2cpg.Ast
import io.joern.x2cpg.ValidationMode
import io.shiftleft.codepropertygraph.generated.ControlStructureTypes
import io.shiftleft.codepropertygraph.generated.DispatchTypes
import io.shiftleft.codepropertygraph.generated.Operators
import io.shiftleft.codepropertygraph.generated.nodes.AstNodeNew
import io.shiftleft.codepropertygraph.generated.nodes.NewLocal
import org.jetbrains.kotlin.psi.KtAnnotationEntry
import org.jetbrains.kotlin.psi.KtBlockExpression
import org.jetbrains.kotlin.psi.KtBreakExpression
import org.jetbrains.kotlin.psi.KtClassOrObject
import org.jetbrains.kotlin.psi.KtContainerNodeForControlStructureBody
import org.jetbrains.kotlin.psi.KtContinueExpression
import org.jetbrains.kotlin.psi.KtDoWhileExpression
import org.jetbrains.kotlin.psi.KtExpression
import org.jetbrains.kotlin.psi.KtForExpression
import org.jetbrains.kotlin.psi.KtIfExpression
import org.jetbrains.kotlin.psi.KtNameReferenceExpression
import org.jetbrains.kotlin.psi.KtNamedFunction
import org.jetbrains.kotlin.psi.KtProperty
import org.jetbrains.kotlin.psi.KtPsiUtil
import org.jetbrains.kotlin.psi.KtThisExpression
import org.jetbrains.kotlin.psi.KtThrowExpression
import org.jetbrains.kotlin.psi.KtTryExpression
import org.jetbrains.kotlin.psi.KtWhenConditionInRange
import org.jetbrains.kotlin.psi.KtWhenConditionIsPattern
import org.jetbrains.kotlin.psi.KtWhenConditionWithExpression
import org.jetbrains.kotlin.psi.KtWhenEntry
import org.jetbrains.kotlin.psi.KtWhenExpression
import org.jetbrains.kotlin.psi.KtWhileExpression

import scala.jdk.CollectionConverters.*

trait AstForStatementsCreator(implicit withSchemaValidation: ValidationMode) {
  this: AstCreator =>

  def astForFor(expr: KtForExpression, annotations: Seq[KtAnnotationEntry] = Seq()): Ast = {
    val outAst =
      if (expr.getDestructuringDeclaration != null) astForForWithDestructuringLHS(expr)
      else astForForWithSimpleVarLHS(expr)
    outAst.withChildren(annotations.map(astForAnnotationEntry))
  }

  // e.g. lowering:
  // for `for ((d1, d2) in l) { <statements> }`
  // BLOCK
  //     LOCAL iterator
  //     loweringOf{iterator = l.iterator()}
  //     CONTROL_STRUCTURE (while)
  //         --AST[order.1]--> loweringOf{iterator.hasNext()}
  //         --AST[order.2]--> BLOCK
  //                            |-> LOCAL d1
  //                            |-> LOCAL d2
  //                            |-> LOCAL tmp
  //                            |-> loweringOf{tmp = iterator.next()}
  //                            |-> loweringOf{d1 = tmp.component1()}
  //                            |-> loweringOf{d2 = tmp.component2()}
  //                            |-> <statements>
  //
  private def astForForWithDestructuringLHS(expr: KtForExpression): Ast = {
    val loopRangeText         = expr.getLoopRange.getText
    val iteratorName          = s"${Constants.IteratorPrefix}${iteratorKeyPool.next}"
    val localForIterator      = localNode(expr, iteratorName, shortenCode(iteratorName), TypeConstants.Any)
    val iteratorAssignmentLhs = identifierNode(expr, iteratorName, shortenCode(iteratorName), TypeConstants.Any)
    val iteratorLocalAst      = Ast(localForIterator).withRefEdge(iteratorAssignmentLhs, localForIterator)

    // TODO: maybe use a different method here, one which does not translate `kotlin.collections.List` to `java.util.List`
    val loopRangeExprTypeFullName       = registerType(exprTypeFullName(expr.getLoopRange).getOrElse(TypeConstants.Any))
    val iteratorAssignmentRhsIdentifier =
      identifierNode(expr, loopRangeText, shortenCode(loopRangeText), loopRangeExprTypeFullName)
        .argumentIndex(0)
    val iteratorAssignmentRhs = callNode(
      expr.getLoopRange,
      shortenCode(s"$loopRangeText.${Constants.GetIteratorMethodName}()"),
      Constants.GetIteratorMethodName,
      s"$loopRangeExprTypeFullName.${Constants.GetIteratorMethodName}:${Constants.JavaUtilIterator}()",
      DispatchTypes.DYNAMIC_DISPATCH,
      Some(s"${Constants.JavaUtilIterator}()"),
      Some(Constants.JavaUtilIterator)
    )

    val iteratorAssignmentRhsAst =
      callAst(iteratorAssignmentRhs, Seq(), Option(Ast(iteratorAssignmentRhsIdentifier)))

    val iteratorAssignment =
      operatorCallNode(expr, shortenCode(s"$iteratorName = ${iteratorAssignmentRhs.code}"), Operators.assignment, None)
    val iteratorAssignmentAst = callAst(iteratorAssignment, List(Ast(iteratorAssignmentLhs), iteratorAssignmentRhsAst))

    val conditionIdentifier =
      identifierNode(expr, loopRangeText, shortenCode(loopRangeText), loopRangeExprTypeFullName).argumentIndex(0)

    val hasNextFullName =
      s"${Constants.CollectionsIteratorName}.${Constants.HasNextIteratorMethodName}:${TypeConstants.JavaLangBoolean}()"
    val controlStructureCondition = callNode(
      expr.getLoopRange,
      shortenCode(s"$iteratorName.${Constants.HasNextIteratorMethodName}()"),
      Constants.HasNextIteratorMethodName,
      hasNextFullName,
      DispatchTypes.DYNAMIC_DISPATCH,
      Some(s"${TypeConstants.JavaLangBoolean}()"),
      Some(TypeConstants.JavaLangBoolean)
    ).argumentIndex(0)
    val controlStructureConditionAst =
      callAst(controlStructureCondition, List(), Option(Ast(conditionIdentifier)))

    val destructuringDeclEntries   = expr.getDestructuringDeclaration.getEntries
    val localsForDestructuringVars = localsForDestructuringEntries(expr.getDestructuringDeclaration)

    val tmpName     = s"${Constants.TmpLocalPrefix}${tmpKeyPool.next}"
    val localForTmp = localNode(expr, tmpName, shortenCode(tmpName), TypeConstants.Any)
    scope.addToScope(localForTmp.name, localForTmp)
    val localForTmpAst = Ast(localForTmp)

    val tmpIdentifier          = identifierNode(expr, tmpName, shortenCode(tmpName), TypeConstants.Any)
    val tmpIdentifierAst       = Ast(tmpIdentifier).withRefEdge(tmpIdentifier, localForTmp)
    val iteratorNextIdentifier =
      identifierNode(expr, iteratorName, shortenCode(iteratorName), TypeConstants.Any).argumentIndex(0)
    val iteratorNextIdentifierAst = Ast(iteratorNextIdentifier).withRefEdge(iteratorNextIdentifier, localForIterator)

    val iteratorNextCall = callNode(
      expr.getLoopRange,
      shortenCode(s"${iteratorNextIdentifier.code}.${Constants.NextIteratorMethodName}()"),
      Constants.NextIteratorMethodName,
      s"${Constants.CollectionsIteratorName}.${Constants.NextIteratorMethodName}:${TypeConstants.JavaLangObject}()",
      DispatchTypes.DYNAMIC_DISPATCH,
      Some(s"${TypeConstants.JavaLangObject}()"),
      Some(TypeConstants.JavaLangObject)
    )

    val iteratorNextCallAst =
      callAst(iteratorNextCall, Seq(), Option(iteratorNextIdentifierAst))
    val tmpParameterNextAssignment =
      operatorCallNode(expr, shortenCode(s"$tmpName = ${iteratorNextCall.code}"), Operators.assignment, None)
    val tmpParameterNextAssignmentAst = callAst(tmpParameterNextAssignment, List(tmpIdentifierAst, iteratorNextCallAst))

    val assignmentsForEntries =
      destructuringDeclEntries.asScala.filterNot(_.getText == Constants.UnusedDestructuringEntryText).zipWithIndex.map {
        case (entry, idx) =>
          val rhsBaseAst =
            astWithRefEdgeMaybe(
              localForTmp.name,
              identifierNode(entry, localForTmp.name, shortenCode(localForTmp.name), localForTmp.typeFullName)
                .argumentIndex(0)
            )
          assignmentAstForDestructuringEntry(entry, rhsBaseAst, idx + 1)
      }

    val stmtAsts                = astsForExpression(expr.getBody)
    val controlStructureBody    = blockNode(expr.getBody, "", "")
    val controlStructureBodyAst = blockAst(
      controlStructureBody,
      localsForDestructuringVars.toList ++
        List(localForTmpAst, tmpParameterNextAssignmentAst) ++
        assignmentsForEntries ++
        stmtAsts
    )

    val _controlStructureAst = whileAst(expr, Some(controlStructureConditionAst), Seq(controlStructureBodyAst))
    blockAst(
      blockNode(expr, Constants.CodeForLoweredForBlock, ""),
      List(iteratorLocalAst, iteratorAssignmentAst, _controlStructureAst)
    )
  }

  // e.g. lowering:
  // for `for (one in l) { <statements> }`
  // BLOCK
  //     LOCAL iterator
  //     loweringOf{iterator = l.iterator()}
  //     CONTROL_STRUCTURE (while)
  //         --AST[order.1]--> loweringOf{iterator.hasNext()}
  //         --AST[order.2]--> BLOCK
  //                            |-> LOCAL one
  //                            |-> loweringOf{one = iterator.next()}
  //                            |-> <statements>
  //
  private def astForForWithSimpleVarLHS(expr: KtForExpression): Ast = {
    val loopRangeText         = expr.getLoopRange.getText
    val iteratorName          = s"${Constants.IteratorPrefix}${iteratorKeyPool.next}"
    val iteratorLocal         = localNode(expr, iteratorName, iteratorName, TypeConstants.Any)
    val iteratorAssignmentLhs = identifierNode(expr, iteratorName, iteratorName, TypeConstants.Any)
    val iteratorLocalAst      = Ast(iteratorLocal).withRefEdge(iteratorAssignmentLhs, iteratorLocal)

    val loopRangeExprTypeFullName = registerType(exprTypeFullName(expr.getLoopRange).getOrElse(TypeConstants.Any))

    val iteratorAssignmentRhsIdentifier =
      identifierNode(expr, loopRangeText, shortenCode(loopRangeText), loopRangeExprTypeFullName)
        .argumentIndex(0)
    val iteratorAssignmentRhs = callNode(
      expr.getLoopRange,
      shortenCode(s"$loopRangeText.${Constants.GetIteratorMethodName}()"),
      Constants.GetIteratorMethodName,
      s"$loopRangeExprTypeFullName.${Constants.GetIteratorMethodName}:${Constants.JavaUtilIterator}()",
      DispatchTypes.DYNAMIC_DISPATCH,
      Some(s"${Constants.JavaUtilIterator}()"),
      Some(Constants.JavaUtilIterator)
    )

    val iteratorAssignmentRhsAst =
      callAst(iteratorAssignmentRhs, Seq(), Option(Ast(iteratorAssignmentRhsIdentifier)))
    val iteratorAssignment =
      operatorCallNode(expr, shortenCode(s"$iteratorName = ${iteratorAssignmentRhs.code}"), Operators.assignment, None)

    val iteratorAssignmentAst = callAst(iteratorAssignment, List(Ast(iteratorAssignmentLhs), iteratorAssignmentRhsAst))

    val conditionIdentifier =
      identifierNode(expr, loopRangeText, loopRangeText, loopRangeExprTypeFullName).argumentIndex(0)

    val hasNextFullName =
      s"${Constants.CollectionsIteratorName}.${Constants.HasNextIteratorMethodName}:${TypeConstants.JavaLangBoolean}()"
    val controlStructureCondition = callNode(
      expr.getLoopRange,
      shortenCode(s"$iteratorName.${Constants.HasNextIteratorMethodName}()"),
      Constants.HasNextIteratorMethodName,
      hasNextFullName,
      DispatchTypes.DYNAMIC_DISPATCH,
      Some(s"${TypeConstants.JavaLangBoolean}()"),
      Some(TypeConstants.JavaLangBoolean)
    ).argumentIndex(0)
    val controlStructureConditionAst =
      callAst(controlStructureCondition, List(), Option(Ast(conditionIdentifier)))

    val loopParameterTypeFullName = registerType(
      bindingUtils
        .getVariableDesc(expr.getLoopParameter)
        .flatMap(desc => nameRenderer.typeFullName(desc.getType))
        .getOrElse(TypeConstants.Any)
    )
    val loopParameterName  = expr.getLoopParameter.getText
    val loopParameterLocal =
      localNode(expr, loopParameterName, shortenCode(loopParameterName), loopParameterTypeFullName)
    scope.addToScope(loopParameterName, loopParameterLocal)

    val loopParameterIdentifier =
      identifierNode(expr, loopParameterName, shortenCode(loopParameterName), TypeConstants.Any)
    val loopParameterAst = Ast(loopParameterLocal).withRefEdge(loopParameterIdentifier, loopParameterLocal)

    val iteratorNextIdentifier =
      identifierNode(expr, iteratorName, shortenCode(iteratorName), TypeConstants.Any).argumentIndex(0)
    val iteratorNextIdentifierAst = Ast(iteratorNextIdentifier).withRefEdge(iteratorNextIdentifier, iteratorLocal)

    val iteratorNextCall = callNode(
      expr.getLoopParameter,
      shortenCode(s"$iteratorName.${Constants.NextIteratorMethodName}()"),
      Constants.NextIteratorMethodName,
      s"${Constants.CollectionsIteratorName}.${Constants.NextIteratorMethodName}:${TypeConstants.JavaLangObject}()",
      DispatchTypes.DYNAMIC_DISPATCH,
      Some(s"${TypeConstants.JavaLangObject}()"),
      Some(TypeConstants.JavaLangObject)
    )
    val iteratorNextCallAst =
      callAst(iteratorNextCall, Seq(), Option(iteratorNextIdentifierAst))
    val loopParameterNextAssignment =
      operatorCallNode(expr, shortenCode(s"$loopParameterName = ${iteratorNextCall.code}"), Operators.assignment, None)
    val loopParameterNextAssignmentAst =
      callAst(loopParameterNextAssignment, List(Ast(loopParameterIdentifier), iteratorNextCallAst))

    val stmtAsts                = astsForExpression(expr.getBody)
    val controlStructureBody    = blockNode(expr.getBody, "", "")
    val controlStructureBodyAst =
      blockAst(controlStructureBody, List(loopParameterAst, loopParameterNextAssignmentAst) ++ stmtAsts)

    val _controlStructureAst = whileAst(expr, Some(controlStructureConditionAst), Seq(controlStructureBodyAst))
    blockAst(
      blockNode(expr, Constants.CodeForLoweredForBlock, ""),
      List(iteratorLocalAst, iteratorAssignmentAst, _controlStructureAst)
    )
  }

  def astForIf(expr: KtIfExpression, annotations: Seq[KtAnnotationEntry] = Seq()): Ast = {
    val isChildOfControlStructureBody = expr.getParent.isInstanceOf[KtContainerNodeForControlStructureBody]
    if (KtPsiUtil.isStatement(expr) && !isChildOfControlStructureBody) astForIfAsControlStructure(expr, annotations)
    else astForIfAsExpression(expr, annotations)
  }

  private def astForIfAsControlStructure(expr: KtIfExpression, annotations: Seq[KtAnnotationEntry] = Seq()): Ast = {
    val conditionAst = astsForExpression(expr.getCondition).headOption
    val thenAst      = wrapMultipleInBlock(astsForExpression(expr.getThen), line(expr.getThen))
    val elseAst      =
      Option(expr.getElse).map(elseExpr => wrapMultipleInBlock(astsForExpression(elseExpr), line(elseExpr)))

    val ifAst = ifThenElseAst(expr, conditionAst, thenAst, elseAst)
    ifAst.withChildren(annotations.map(astForAnnotationEntry))
  }

  def astForIfAsExpression(expr: KtIfExpression, annotations: Seq[KtAnnotationEntry] = Seq()): Ast = {
    val conditionAsts = astsForExpression(expr.getCondition)
    val thenAsts      = astsForExpression(expr.getThen)
    val elseAsts      = Option(expr.getElse).toSeq.flatMap(astsForExpression(_))

    val allAsts = (conditionAsts ++ thenAsts ++ elseAsts).toList
    if (allAsts.nonEmpty) {
      val returnTypeFullName = registerType(exprTypeFullName(expr).getOrElse(TypeConstants.Any))
      val node               =
        operatorCallNode(expr, code(expr), Operators.conditional, Option(returnTypeFullName))
      callAst(node, allAsts)
        .withChildren(annotations.map(astForAnnotationEntry))
    } else {
      logger.warn("Could not create ASTs for condition-then-else of conditional.")
      astForUnknown(expr, annotations)
    }
  }

  def astForWhile(expr: KtWhileExpression, annotations: Seq[KtAnnotationEntry] = Seq()): Ast = {
    val conditionAst = astsForExpression(expr.getCondition).headOption
    val stmtAsts     = astsForExpression(expr.getBody)
    whileAst(expr, conditionAst, stmtAsts).withChildren(annotations.map(astForAnnotationEntry))
  }

  def astForDoWhile(expr: KtDoWhileExpression, annotations: Seq[KtAnnotationEntry] = Seq()): Ast = {
    val conditionAst = astsForExpression(expr.getCondition).headOption
    val stmtAsts     = astsForExpression(expr.getBody)
    doWhileAst(expr, conditionAst, stmtAsts).withChildren(annotations.map(astForAnnotationEntry))
  }

  private def astForWhenAsStatement(expr: KtWhenExpression): Ast = {
    val (subjectAsts, subjectRef) = astsForWhenSubject(expr)
    val astForSubject             = Option(expr.getSubjectExpression) match {
      case Some(subjectExpression) =>
        subjectExpression match {
          case property: KtProperty =>
            val block = blockNode(property, "", "")
            blockAst(block, subjectAsts.toList)
          case _ =>
            subjectAsts.toList match {
              case Nil         => Ast()
              case only :: Nil => only
              case many        => blockAst(blockNode(subjectExpression, "", ""), many)
            }
        }
      case _ =>
        logger.warn(s"Subject Expression empty in this file '$relativizedPath'.")
        Ast()
    }

    val astsForEntries =
      withIndex(expr.getEntries.asScala.toList) { (e, idx) =>
        astsForWhenEntry(e, idx, subjectRef)
      }.flatten

    val switchBlockNode = blockNode(expr, expr.getEntries.asScala.map(_.getText).mkString("\n"), TypeConstants.Any)
    val astForBlock     = blockAst(switchBlockNode, astsForEntries.toList)
    val codeForSwitch   = Option(expr.getSubjectExpression)
      .map(_.getText)
      .map { text => s"${Constants.WhenKeyword}($text)" }
      .getOrElse(Constants.WhenKeyword)
    val switchNode = controlStructureNode(expr, ControlStructureTypes.SWITCH, shortenCode(codeForSwitch))
    val ast        = Ast(switchNode).withChildren(List(astForSubject, astForBlock))
    // TODO: rewrite this as well
    astForSubject.root match {
      case Some(root) => ast.withConditionEdge(switchNode, root)
      case None       => ast
    }
  }

  def astForWhenAsExpression(expr: KtWhenExpression): Ast = {
    val callNode = operatorCallNode(expr, "<operator>.when", "<operator>.when", None)

    if (expr.getSubjectExpression == null) {
      logger.warn(s"Subject Expression empty in this file '$relativizedPath'.")
    }
    val (subjectExpressionAsts, subjectRef) = astsForWhenSubject(expr)
    val subjectBlock                        = blockNode(expr.getSubjectExpression, "", "")
    val subjectBlockAst                     = blockAst(subjectBlock, subjectExpressionAsts.toList)

    val argAsts = expr.getEntries.asScala.toList.map { e =>
      val block         = blockNode(e, "", "")
      val conditionAsts = astsForWhenConditions(e, subjectRef)
      val bodyAsts      = astsForExpression(e.getExpression)
      blockAst(block, (conditionAsts ++ bodyAsts).toList)
    }
    callAst(callNode, List(subjectBlockAst) ++ argAsts)
  }

  private def astForNoArgWhen(expr: KtWhenExpression): Ast = {
    assert(expr.getSubjectExpression == null)

    val typeFullName = registerType(exprTypeFullName(expr).getOrElse(TypeConstants.Any))
    var elseAst: Ast = Ast() // Initialize this as `Ast()` instead of `null`, as there is no guarantee of else block

    // In reverse order than expr.getEntries since that is the order
    // we need for nested Operators.conditional construction.
    expr.getEntries.asScala.reverse.foreach { entry =>
      entry.getConditions.headOption match {
        case Some(cond) =>
          // Comma-separated conditions of one entry are alternatives.
          val condAst = astsForWhenConditions(entry, None)
            .reduceLeftOption { (lhs, rhs) =>
              val orNode = operatorCallNode(
                entry,
                entry.getConditions.map(_.getText).mkString(", "),
                Operators.logicalOr,
                Some(TypeConstants.JavaLangBoolean)
              )
              callAst(orNode, Seq(lhs, rhs))
            }
            .getOrElse(Ast(unknownNode(cond, code(cond))))

          val entryExprAst = astsForExpression(entry.getExpression).head
          val callNode     =
            operatorCallNode(cond, Operators.conditional, Operators.conditional, Some(typeFullName))
          elseAst = callAst(callNode, Seq(condAst, entryExprAst, elseAst))
        case None =>
          // This is the 'else' branch of 'when'.
          // and thus first in reverse order, if exists
          elseAst = astsForExpression(entry.getExpression).head
      }
    }
    elseAst
  }

  // Lowers the conditions of one `when` entry. Shared by the statement, value and subject-less forms.
  private def astsForWhenConditions(entry: KtWhenEntry, subjectRef: Option[() => Ast]): Seq[Ast] = {
    lazy val booleanType = Some(registerType(TypeConstants.JavaLangBoolean))
    entry.getConditions.toSeq.flatMap {
      case cond: KtWhenConditionWithExpression =>
        astsForExpression(cond.getExpression)
      case cond: KtWhenConditionInRange =>
        val operator = if (cond.isNegated) Operators.notIn else Operators.in
        val args     = subjectRef.map(_.apply()).toSeq ++ astsForExpression(cond.getRangeExpression)
        Seq(callAst(operatorCallNode(cond, code(cond), operator, booleanType), args))
      case cond: KtWhenConditionIsPattern =>
        val typeAst = Option(cond.getTypeReference)
          .map(astForTypeReference)
          .getOrElse(Ast(unknownNode(cond, code(cond))))
        val args = subjectRef.map(_.apply()).toSeq :+ typeAst
        Seq(callAst(operatorCallNode(cond, code(cond), Operators.is, booleanType), args))
      case cond =>
        logger.debug(
          s"Creating empty AST node for unknown condition expression `${cond.getClass}` with text `${cond.getText}`."
        )
        Seq(Ast(unknownNode(cond, code(cond))))
    }
  }

  // Lowers the subject of a `when`, together with a factory for fresh references to it, as `in`/`is` conditions need
  // the subject as an operand and an AST node cannot be shared.
  private def astsForWhenSubject(expr: KtWhenExpression): (Seq[Ast], Option[() => Ast]) = {
    Option(expr.getSubjectExpression) match {
      case None          => (Seq.empty, None)
      case Some(subject) =>
        val subjectAsts = astsForExpression(subject)
        val hasInOrIs   = expr.getEntries.asScala.exists(_.getConditions.exists {
          case _: KtWhenConditionInRange | _: KtWhenConditionIsPattern => true
          case _                                                       => false
        })
        subject match {
          case property: KtProperty =>
            (subjectAsts, Some(subjectRefForProperty(property)))
          case _: KtNameReferenceExpression | _: KtThisExpression =>
            val subjectAst = subjectAsts.lastOption.getOrElse(Ast(unknownNode(subject, code(subject))))
            val ref        = () =>
              subjectAst.root
                .collect { case node: AstNodeNew => subjectAst.subTreeCopy(node) }
                .getOrElse(subjectAst)
            (subjectAsts, Some(ref))
          case _ if hasInOrIs && subjectAsts.nonEmpty =>
            subjectInTmpLocal(subject, subjectAsts)
          case _ =>
            (subjectAsts, None)
        }
    }
  }

  private def subjectRefForProperty(property: KtProperty): () => Ast = {
    val name         = Option(property.getName).getOrElse(Constants.CodePropUndefinedValue)
    val typeFullName = Option(property.getTypeReference)
      .flatMap(bindingUtils.getTypeRefType)
      .flatMap(nameRenderer.typeFullName)
      .orElse(Option(property.getInitializer).flatMap(exprTypeFullName))
      .getOrElse(TypeConstants.Any)
    () => astWithRefEdgeMaybe(name, identifierNode(property, name, name, registerType(typeFullName)))
  }

  private def subjectInTmpLocal(subject: KtExpression, subjectAsts: Seq[Ast]): (Seq[Ast], Option[() => Ast]) = {
    val tmpName      = s"${Constants.TmpLocalPrefix}${tmpKeyPool.next}"
    val typeFullName = registerType(exprTypeFullName(subject).getOrElse(TypeConstants.Any))
    val tmpLocal     = localNode(subject, tmpName, shortenCode(tmpName), typeFullName)
    scope.addToScope(tmpName, tmpLocal)
    val tmpRef         = () => astWithRefEdgeMaybe(tmpName, identifierNode(subject, tmpName, tmpName, typeFullName))
    val assignmentNode =
      operatorCallNode(subject, shortenCode(s"$tmpName = ${subject.getText}"), Operators.assignment, None)
    val assignmentAst = callAst(assignmentNode, Seq(tmpRef(), subjectAsts.last))
    (subjectAsts.dropRight(1) ++ Seq(Ast(tmpLocal), assignmentAst), Some(tmpRef))
  }

  def astForWhen(expr: KtWhenExpression, annotations: Seq[KtAnnotationEntry] = Seq()): Ast = {
    val outAst =
      if (expr.getSubjectExpression != null) {
        if (!KtPsiUtil.isStatement(expr)) {
          astForWhenAsExpression(expr)
        } else {
          astForWhenAsStatement(expr)
        }
      } else {
        astForNoArgWhen(expr)
      }
    outAst.withChildren(annotations.map(astForAnnotationEntry))
  }

  private def astsForWhenEntry(entry: KtWhenEntry, argIdx: Int, subjectRef: Option[() => Ast]): Seq[Ast] = {
    val name =
      if (entry.getElseKeyword == null) s"${Constants.CaseNodePrefix}$argIdx"
      else Constants.DefaultCaseNode
    val jumpNode      = jumpTargetNode(entry, name, code(entry), Some(Constants.CaseNodeParserTypeName))
    val conditionAsts = astsForWhenConditions(entry, subjectRef)
    val exprAsts      = astsForExpression(entry.getExpression)
    Seq(Ast(jumpNode)) ++ conditionAsts ++ Seq(wrapMultipleInBlock(exprAsts, line(entry.getExpression)))
  }

  private def astForTryAsStatement(expr: KtTryExpression): Ast = {
    val tryAst     = astsForExpression(expr.getTryBlock).headOption.getOrElse(Ast())
    val clauseAsts = expr.getCatchClauses.asScala.toSeq.map { catchClause =>
      val catchNode    = controlStructureNode(catchClause, ControlStructureTypes.CATCH, code(catchClause))
      val childrenAsts = astsForExpression(catchClause.getCatchBody)
      Ast(catchNode).withChildren(childrenAsts)
    }
    val finallyAst = Option(expr.getFinallyBlock)
      .map(_.getFinalExpression)
      .map { finallyBlock =>
        val finallyNode  = controlStructureNode(finallyBlock, ControlStructureTypes.FINALLY, code(finallyBlock))
        val childrenAsts = astsForExpression(finallyBlock)
        Ast(finallyNode).withChildren(childrenAsts)
      }
    tryCatchAst(expr, tryAst, clauseAsts, finallyAst)
  }

  private def astForTryAsExpression(expr: KtTryExpression, annotations: Seq[KtAnnotationEntry] = Seq()): Ast = {
    val typeFullName = registerType(
      // TODO: remove the `last`
      exprTypeFullName(expr.getTryBlock.getStatements.asScala.last).getOrElse(TypeConstants.Any)
    )
    val tryBlockAst = astsForExpression(expr.getTryBlock).headOption.getOrElse(Ast())
    val clauseAsts  = expr.getCatchClauses.asScala.toSeq.flatMap { entry =>
      astsForExpression(entry.getCatchBody)
    }
    val node = operatorCallNode(expr, code(expr), Operators.tryCatch, Option(typeFullName))
    callAst(node, List(tryBlockAst) ++ clauseAsts)
      .withChildren(annotations.map(astForAnnotationEntry))
  }

  // TODO: handle parameters passed to the clauses
  def astForTry(expr: KtTryExpression, annotations: Seq[KtAnnotationEntry] = Seq()): Ast = {
    if (KtPsiUtil.isStatement(expr)) astForTryAsStatement(expr)
    else astForTryAsExpression(expr, annotations)
  }

  def astForBreak(expr: KtBreakExpression): Ast =
    breakAst(expr, code(expr), Option(expr.getLabelName))

  def astForContinue(expr: KtContinueExpression): Ast =
    continueAst(expr, code(expr), Option(expr.getLabelName))

  def astForThrowExpression(expr: KtThrowExpression, annotations: Seq[KtAnnotationEntry] = Seq()): Ast = {
    val thrownValue = astsForExpression(expr.getThrownExpression)
    thrownValue.headOption.flatMap(_.root).collect { case node: AstNodeNew =>
      node.order(1)
    }
    val node            = controlStructureNode(expr, ControlStructureTypes.THROW, code(expr))
    val astWithChildren = Ast(node)
      .withChildren(thrownValue)
      .withChildren(annotations.map(astForAnnotationEntry))
    thrownValue.headOption.flatMap(_.root) match {
      case Some(thrownRoot) => astWithChildren.withArgEdge(node, thrownRoot)
      case None             => astWithChildren
    }
  }

  def astForBlock(
    expr: KtBlockExpression,
    pushToScope: Boolean = true,
    localsForCaptures: List[NewLocal] = List(),
    implicitReturnAroundLastStatement: Boolean = false,
    preStatements: Option[Seq[Ast]] = None
  ): Ast = {
    val typeFullName = registerType(exprTypeFullName(expr).getOrElse(TypeConstants.Any))
    val node         = blockNode(expr, expr.getStatements.asScala.map(_.getText).mkString("\n"), typeFullName)
    if (pushToScope) scope.pushNewScope(node)
    val statements = expr.getStatements.asScala.toSeq.filter { stmt =>
      !stmt.isInstanceOf[KtNamedFunction] && !stmt.isInstanceOf[KtClassOrObject]
    }
    val declarations = expr.getStatements.asScala.toSeq.collect {
      case fn: KtNamedFunction         => fn
      case classOrObj: KtClassOrObject => classOrObj
    }
    val declarationAsts          = declarations.flatMap(astsForDeclaration)
    val allStatementsButLast     = statements.dropRight(1)
    val allStatementsButLastAsts = allStatementsButLast.flatMap(astsForExpression(_))

    val lastStatementAstWithTail =
      if (implicitReturnAroundLastStatement && statements.nonEmpty) {
        val _returnNode          = returnNode(statements.last, Constants.RetCode)
        val astsForLastStatement = astsForExpression(statements.last)
        if (astsForLastStatement.isEmpty)
          (Seq(), None)
        else
          (
            astsForLastStatement.dropRight(1),
            Some(returnAst(_returnNode, Seq(astsForLastStatement.lastOption.getOrElse(Ast()))))
          )
      } else if (statements.nonEmpty) {
        val astsForLastStatement = astsForExpression(statements.last)
        if (astsForLastStatement.isEmpty)
          (Seq(), None)
        else
          (astsForLastStatement.dropRight(1), Some(astsForLastStatement.lastOption.getOrElse(Ast())))
      } else (Seq(), None)

    if (pushToScope) scope.popScope()
    val childrenAsts = localsForCaptures.map(Ast(_)) ++
      preStatements.getOrElse(Seq()) ++
      declarationAsts ++
      allStatementsButLastAsts ++
      lastStatementAstWithTail._1 ++
      lastStatementAstWithTail._2.map(Seq(_)).getOrElse(Seq())
    blockAst(node, childrenAsts)
  }
}
