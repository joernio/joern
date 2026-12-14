package io.joern.javasrc2cpg.astcreation.expressions

import com.github.javaparser.ast.Node
import scala.jdk.OptionConverters.RichOptional
import com.github.javaparser.ast.expr.{FieldAccessExpr, MethodCallExpr, NameExpr}
import com.github.javaparser.resolution.declarations.ResolvedFieldDeclaration
import io.joern.javasrc2cpg.astcreation.{AstCreator, ExpectedType}
import io.joern.javasrc2cpg.util.NameConstants
import io.joern.x2cpg.Ast
import io.shiftleft.codepropertygraph.generated.nodes.{NewLocal, NewMethodParameterIn, NewTypeRef}

import scala.util.Success
import io.joern.javasrc2cpg.scope.Scope.{CapturedVariable, NotInScope, ScopeMember, SimpleVariable}
import org.slf4j.LoggerFactory
import io.joern.x2cpg.utils.AstPropertiesUtil.*
import io.shiftleft.codepropertygraph.generated.Operators

trait AstForNameExpressionsCreator { this: AstCreator =>

  private val logger = LoggerFactory.getLogger(this.getClass)

  private[expressions] def astForNameExpr(nameExpr: NameExpr, expectedType: ExpectedType): Ast = {
    val name         = nameExpr.getName.toString
    val typeFullName = expressionReturnTypeFullName(nameExpr)
      .orElse(getTypeFullName(expectedType))
      .map(typeInfoCalc.registerType)

    scope.lookupVariable(name) match {
      case NotInScope =>
        astForStaticImportOrUnknown(nameExpr, name, typeFullName)

      case SimpleVariable(variable: ScopeMember) =>
        createImplicitBaseFieldAccess(
          variable.isStatic,
          scope.enclosingTypeDecl.name.get,
          scope.enclosingTypeDecl.fullName.get,
          nameExpr,
          variable.name,
          variable.typeFullName
        )

      case SimpleVariable(variable) =>
        val mangledName = variable.mangledName
        val identifier  =
          identifierNode(nameExpr, mangledName, mangledName, typeFullName.getOrElse(defaultTypeFallback()))
        val captured = variable.node match {
          case param: NewMethodParameterIn => Some(param)
          case local: NewLocal             => Some(local)
          case _                           => None
        }
        Ast(identifier).withRefEdges(identifier, captured.toList)

      case capturedVariable: CapturedVariable =>
        scope.registerCaptureUse(capturedVariable)
        astForCapturedVariable(nameExpr, capturedVariable)
    }
  }

  private[expressions] def createImplicitBaseFieldAccess(
    isStatic: Boolean,
    baseTypeDeclName: String,
    baseTypeDeclFullName: String,
    node: Node,
    fieldName: String,
    fieldTypeFullName: String
  ): Ast = {
    val base =
      if (isStatic) {
        typeInfoCalc.registerType(baseTypeDeclFullName)
        val typ = NewTypeRef()
          .code(baseTypeDeclName)
          .typeFullName(baseTypeDeclFullName)
          .lineNumber(line(node))
          .columnNumber(column(node))
        Ast(typ)
      } else {
        val identifier = identifierNode(node, NameConstants.This, NameConstants.This, baseTypeDeclFullName)
        val refsTo     = scope.lookupVariable(NameConstants.This).variableNode.toList
        Ast(identifier).withRefEdges(identifier, refsTo)
      }
    fieldAccessAst(node, node, base, s"${base.rootCodeOrEmpty}.$fieldName", fieldName, fieldTypeFullName)
  }

  private def astForStaticImportOrUnknown(nameExpr: NameExpr, name: String, typeFullName: Option[String]): Ast = {
    tryWithSafeStackOverflow(nameExpr.resolve()) match {
      case Success(value: ResolvedFieldDeclaration) =>
        createImplicitBaseFieldAccess(
          value.asField().isStatic,
          typeInfoCalc.name(value.declaringType()).getOrElse(defaultTypeFallback()),
          typeInfoCalc.fullName(value.declaringType()).getOrElse(defaultTypeFallback()),
          nameExpr,
          name,
          typeFullName.getOrElse(defaultTypeFallback())
        )

      case _ =>
        scope.lookupStaticImport(name).filterNot(_ => isTypeQualifier(nameExpr, name)) match {
          case Some(declaringTypeFullName) =>
            createImplicitBaseFieldAccess(
              isStatic = true,
              declaringTypeFullName.split('.').last,
              declaringTypeFullName,
              nameExpr,
              name,
              typeFullName.getOrElse(defaultTypeFallback())
            )

          case None =>
            Ast(identifierNode(nameExpr, name, name, typeFullName.getOrElse(defaultTypeFallback())))
        }
    }
  }

  /** A name used as the qualifier of a field access or method call that cannot be resolved as a field, but is either an
    * imported type or part of an otherwise resolvable expression, refers to a type (e.g., `System` in `System.out`) and
    * must not be mistaken for a statically imported field.
    */
  private def isTypeQualifier(nameExpr: NameExpr, name: String): Boolean = {
    val qualifiedExpr = nameExpr.getParentNode.toScala.collect {
      case access: FieldAccessExpr if access.getScope eq nameExpr              => access
      case call: MethodCallExpr if call.getScope.toScala.exists(_ eq nameExpr) => call
    }
    qualifiedExpr.exists { expr =>
      scope.lookupType(name, includeWildcards = false).isDefined || expressionReturnTypeFullName(expr).isDefined
    }
  }

  private def astForCapturedVariable(nameExpr: NameExpr, capturedVariable: CapturedVariable): Ast = {
    val variable      = capturedVariable.variable
    val typeDeclChain = capturedVariable.typeDeclChain

    scope.lookupVariable("this") match {
      case NotInScope | CapturedVariable(_, _) =>
        logger.warn(
          s"Attempted to create AST for captured variable ${variable.name}, but could not find `this` param in direct scope."
        )
        Ast(identifierNode(nameExpr, variable.mangledName, variable.mangledName, variable.typeFullName))

      case SimpleVariable(scopeVariable) =>
        val thisIdentifier =
          identifierNode(nameExpr, scopeVariable.mangledName, scopeVariable.mangledName, scopeVariable.typeFullName)
        val thisAst = Ast(thisIdentifier).withRefEdge(thisIdentifier, scopeVariable.node)

        val outerClassChain = typeDeclChain.foldLeft(thisAst) { case (accAst, typeDecl) =>
          val rootNode = operatorCallNode(
            nameExpr,
            s"${accAst.rootCodeOrEmpty}.${NameConstants.OuterClass}",
            Operators.fieldAccess,
            Some(typeDecl.fullName)
          )

          val outerClassIdentifier = fieldIdentifierNode(nameExpr, NameConstants.OuterClass, NameConstants.OuterClass)
          callAst(rootNode, List(accAst, Ast(outerClassIdentifier)))
        }

        val finalFieldAccess = operatorCallNode(
          nameExpr,
          s"${outerClassChain.rootCodeOrEmpty}.${variable.mangledName}",
          Operators.fieldAccess,
          Some(variable.typeFullName)
        )

        val captureFieldIdentifier = fieldIdentifierNode(nameExpr, variable.mangledName, variable.name)
        callAst(finalFieldAccess, List(outerClassChain, Ast(captureFieldIdentifier)))
    }
  }
}
