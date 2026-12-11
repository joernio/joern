package io.joern.php2cpg.astcreation

import io.joern.php2cpg.astcreation.AstCreator.NameConstants
import io.joern.php2cpg.datastructures.ArrayIndexTracker
import io.joern.php2cpg.parser.Domain.*
import io.joern.php2cpg.utils.{BlockScope, MethodScope}
import io.joern.x2cpg.Defines.UnresolvedNamespace
import io.joern.x2cpg.utils.AstPropertiesUtil.RootProperties
import io.joern.x2cpg.utils.OffsetUtils
import io.joern.x2cpg.{Ast, Defines, ValidationMode}
import io.shiftleft.codepropertygraph.generated.nodes.*
import io.shiftleft.codepropertygraph.generated.{EdgeTypes, EvaluationStrategies, ModifierTypes, NodeTypes}
import io.shiftleft.semanticcpg.language.types.structure.NamespaceTraversal

trait AstCreatorHelper(disableFileContent: Boolean)(implicit withSchemaValidation: ValidationMode) { this: AstCreator =>

  protected val globalNamespace: NewNamespaceBlock = globalNamespaceBlock()

  protected def line(phpNode: PhpNode): Option[Int] = phpNode.attributes.lineNumber

  protected def column(phpNode: PhpNode): Option[Int] = None

  protected def lineEnd(phpNode: PhpNode): Option[Int] = phpNode.attributes.lineEndNumber

  protected def columnEnd(phpNode: PhpNode): Option[Int] = None

  protected def code(phpNode: PhpNode): String = "" // Sadly, the Php AST does not carry any code fields

  override protected def offsetSource: Option[OffsetUtils.OffsetSourceType] =
    Option.unless(disableFileContent)(OffsetUtils.OffsetSourceType.Bytes(fileContentBytes, fileCharset))

  // The PHP parser uses -1 to signal it couldn't determine a position (rare parse errors) — treat
  // that as no offset info at all, rather than normalizing a nonsensical value.
  override protected def unadjustedOffset(phpNode: PhpNode): Option[(Int, Int)] = {
    val start = phpNode.attributes.startFilePos
    val end   = phpNode.attributes.endFilePos
    Option.when(start >= 0 && end >= 0)((start, end))
  }

  protected def getTmpIdentifier(
    originNode: PhpNode,
    maybeTypeFullName: Option[String],
    prefix: String = ""
  ): NewIdentifier = {
    val name         = s"${this.scope.getNewVarTmp(prefix)}"
    val typeFullName = maybeTypeFullName.getOrElse(Defines.Any)
    identifierNode(originNode, name, s"$$$name", typeFullName)
  }

  protected def composeMethodFullName(methodName: String): String = {
    scope.resolveFunctionIdentifier(methodName) match {
      case Some(importedMethod)                                         => importedMethod.name
      case None if methodName == NamespaceTraversal.globalNamespaceName => globalNamespace.fullName
      case None                                                         =>
        val nameWithClass = scope.createMethodNameWithSurroundingInformation(methodName)
        scope.getDeduplicatedMethodName(nameWithClass)
    }
  }

  protected def composeMethodFullNameForCall(methodName: String): String = {
    scope.resolveFunctionIdentifier(methodName) match {
      case Some(importedMethod)                                         => importedMethod.name
      case None if methodName == NamespaceTraversal.globalNamespaceName => globalNamespace.fullName
      case None                                                         =>
        val className = getTypeDeclPrefix

        val nameWithClass = List(className, Some(methodName)).flatten.mkString(MethodDelimiter)
        prependNamespacePrefix(nameWithClass)
    }
  }

  protected def prependNamespacePrefix(name: String): String = {
    scope.getEnclosingNamespaceNames.filterNot(_ == NamespaceTraversal.globalNamespaceName) match {
      case Nil   => name
      case names => names.appended(name).mkString(NamespaceDelimiter)
    }
  }

  protected def getAstParentInfo: (String, String) = {
    scope.getEnclosingParentInfo
      .getOrElse((NameConstants.Unknown, NameConstants.Unknown))
  }

  protected def getClosureAstParentInfo: (String, String) = {
    scope.getEnclosingTypeDecl
      .map { scope =>
        (NodeTypes.TYPE_DECL, scope.fullName)
      }
      .getOrElse(getAstParentInfo)
  }

  /** Resolves the class a static call is made on. The keywords `self` and `parent` are replaced by the enclosing class
    * and by the class it extends, both by their full names. Any other name is returned as is, and so is `parent`
    * outside of a class with a parent. Only `self` outside of a class is not resolved.
    *
    * Note that `parent::foo()` is lowered as a static call on the parent class. This is not accurate: it is an instance
    * call on `$this` that is dispatched statically to the parent class.
    */
  protected def resolveStaticReceiver(name: String): Option[String] = name match {
    case NameConstants.Self =>
      scope.getEnclosingTypeDecl.filterNot(_.name == NamespaceTraversal.globalNamespaceName).map(_.fullName)
    case NameConstants.Parent => scope.getEnclosingParentClassName.orElse(Option(name))
    case _                    => Option(name)
  }

  protected def getTypeDeclPrefix: Option[String] =
    scope.getEnclosingTypeDeclTypeName.filterNot(_ == NamespaceTraversal.globalNamespaceName)

  protected def codeForMethodCall(call: PhpCallExpr, targetAst: Ast, name: String): String = {
    val callOperator = if (call.isNullSafe) s"?$InstanceMethodDelimiter" else InstanceMethodDelimiter
    s"${targetAst.rootCodeOrEmpty}$callOperator$name"
  }

  protected def codeForStaticMethodCall(call: PhpCallExpr, targetAst: Option[Ast], name: String): String = {
    targetAst
      .flatMap(_.rootCode)
      .map(className => s"$className$StaticMethodDelimiter$name")
      .getOrElse(name)
  }

  protected def codeForExpr(expr: PhpExpr): String = {
    new String(fileContentBytes.slice(expr.attributes.startFilePos, expr.attributes.endFilePos), fileCharset)
  }

  protected def codeForSingleArrayTmpElemAssign(targetName: String, key: Option[PhpExpr], value: PhpExpr): String = {
    val keyCode = key
      .map(codeForExpr)
      .map(k => s"$k => ")
      .getOrElse("")
    val valueCode = value match {
      case PhpVariable(name: PhpNameExpr, _) =>
        s"$$${name.name}"
      case _ => ""
    }

    s"$$$targetName = array($keyCode$valueCode)"
  }

  protected def dimensionFromSimpleScalar(scalar: PhpSimpleScalar, idxTracker: ArrayIndexTracker): PhpExpr = {
    val maybeIntValue = scalar match {
      case string: PhpString =>
        string.value
          .drop(1)
          .dropRight(1)
          .toIntOption

      case number => number.value.toIntOption
    }

    maybeIntValue match {
      case Some(intValue) =>
        idxTracker.updateValue(intValue)
        PhpInt(intValue.toString, scalar.attributes)

      case None =>
        scalar
    }
  }

  protected def handleVariableOccurrence(
    expr: PhpNode,
    name: String,
    code: Option[String] = None,
    tfn: Option[String] = None,
    modifiers: List[String] = List.empty
  ): NewNode = {
    scope.lookupVariable(name) match {
      case Some(local: NewLocal)
          if scope.isSurroundedByArrowClosure && local.closureBindingId.exists(_.contains("<lambda>")) =>
        local // the contains check ensures that we can capture global variables into an arrow closure
      case Some(param: NewMethodParameterIn)
          if scope.isSurroundedByArrowClosure && !scope.surroundingMethodParams.contains(param.name) =>
        createClosureBindingsForArrowClosure(expr, name)
      case Some(_: NewLocal) if scope.isSurroundedByArrowClosure =>
        createClosureBindingsForArrowClosure(expr, name)
      case _ =>
        scope.lookupVariableInCurrentMethod(name) match {
          case Some(existing) => existing
          case None           =>
            val localCode = if (name == NameConstants.Self) NameConstants.Self else s"$$$name"
            val local     = localNode(expr, name, code.getOrElse(localCode), tfn.getOrElse(Defines.Any))

            modifiers.foreach { modifier =>
              val modNode = modifierNode(expr, modifier)
              diffGraph.addEdge(local, modNode, EdgeTypes.AST)
            }

            scope.addToScope(name, local) match {
              case BlockScope(block, _)                 => diffGraph.addEdge(block, local, EdgeTypes.AST)
              case MethodScope(_, block, _, _, _, _, _) => diffGraph.addEdge(block, local, EdgeTypes.AST)
              case _                                    => // do nothing
            }

            local
        }
    }
  }

  def createClosureCaptureForNode(
    expr: PhpNode,
    name: String,
    innerMethodsIterator: Iterator[MethodScope],
    surroundingMethods: List[MethodScope],
    isInClosure: Boolean = false
  ): Unit = {
    surroundingMethods.foreach { currentMethod =>
      val innerMethodScope = innerMethodsIterator.next()
      val innerMethodNode  = innerMethodScope.methodNode
      val innerMethodRef   = innerMethodScope.methodRefNode
      innerMethodRef match {
        case Some(methodRef) =>
          // A closure's methodRef is already attached to the AST at the closure expression site, so
          // appending it to the enclosing method's body as well would give it two AST parents.
          val isAnonymousClosure = innerMethodNode.fullName.contains(Defines.ClosurePrefix)
          if (!isInClosure && !isAnonymousClosure) {
            scope.getMethodRef(innerMethodNode.fullName) match {
              case None =>
                currentMethod.additionalBodyChildren.append(methodRef)
                scope.addMethodRef(innerMethodNode.fullName, methodRef)
              case _ =>
            }
          }

          val closureBindingId = if (innerMethodNode.fullName.contains(NamespaceTraversal.globalNamespaceName)) {
            s"${innerMethodNode.fullName}:${name}"
          } else {
            s"$relativeFileName:${innerMethodNode.fullName}:${name}"
          }

          val closureLocal = localNode(expr, name, name, Defines.Any, Option(closureBindingId))

          val closureBindingNode = createClosureBinding(closureBindingId)

          scope.lookupVariable(name) match {
            case Some(refLocal) =>
              diffGraph.addEdge(closureBindingNode, refLocal, EdgeTypes.REF)
            case _ => // do nothing
          }

          scope.addVariableToMethodScope(closureLocal.name, closureLocal, innerMethodNode.fullName) match {
            case Some(ms) => diffGraph.addEdge(ms.bodyNode, closureLocal, EdgeTypes.AST)
            case _        => // do nothing
          }

          diffGraph.addNode(closureBindingNode)
          diffGraph.addEdge(methodRef, closureBindingNode, EdgeTypes.CAPTURE)
        case None =>
          logger.warn(s"No methodRef found for capturing global variable in method ${innerMethodNode.fullName}")
      }
    }
  }

  private def createClosureBindingsForArrowClosure(expr: PhpNode, name: String): NewNode = {
    val surroundingIter    = scope.getSurroundingMethodsForArrowClosure.drop(1).iterator
    val surroundingMethods = scope.getSurroundingMethodsForArrowClosure.dropRight(1)
    createClosureCaptureForNode(expr, name, surroundingIter, surroundingMethods, isInClosure = true)
    scope.lookupVariable(name).get
  }

  protected def createClosureBinding(closureBindingId: String): NewClosureBinding =
    NewClosureBinding().closureBindingId(closureBindingId).evaluationStrategy(EvaluationStrategies.BY_SHARING)

  protected def staticInitMethodAst(node: PhpNode, methodNode: NewMethod, body: Ast, returnType: String): Ast = {
    val staticModifier = NewModifier().modifierType(ModifierTypes.STATIC)
    val methodReturn   = methodReturnNode(node, returnType)
    methodAst(methodNode, Nil, body, methodReturn, List(staticModifier))
  }

  protected def astForIdentifierWithLocalRef(ident: NewIdentifier, refLocal: NewNode): Ast =
    Ast(ident).withRefEdge(ident, refLocal)

  protected def getArgsCode(call: PhpCallExpr, arguments: Seq[Ast]): String = {
    arguments
      .zip(call.args.collect { case PhpArg(_, parameterName, _, unpack, _) =>
        val nameCode = parameterName.map(name => s"$name: ").getOrElse("")
        (nameCode, unpack)
      })
      .map {
        case (arg, (parameterName, true))  => s"$parameterName...${arg.rootCodeOrEmpty}"
        case (arg, (parameterName, false)) => s"$parameterName${arg.rootCodeOrEmpty}"
      }
      .mkString(", ")
  }

  protected def getCallName(call: PhpCallExpr, nameAst: Option[Ast]): String = {
    nameAst
      .map(_.rootCodeOrEmpty)
      .getOrElse(call.methodName match {
        case nameExpr: PhpNameExpr => nameExpr.name
        case other                 =>
          logger.error(s"Found unexpected call target type: Crash for now to handle properly later: $other")
          ???
      })
      .split("\\\\") // call names may be fully qualified
      .last
  }

  protected def getMfn(call: PhpCallExpr, name: String): String = {
    lazy val default               = s"$UnresolvedNamespace$MethodDelimiter$name"
    lazy val maybeResolvedFunction = scope.resolveFunctionIdentifier(name)
    call.target match {
      case Some(nameExpr: PhpNameExpr) if call.isStatic =>
        // Static method call with a simple receiver
        resolveStaticReceiver(nameExpr.name) match {
          case Some(className) => s"$className$MethodDelimiter$name"
          case None            => composeMethodFullNameForCall(name)
        }
      case Some(_) =>
        // As soon as we have a dynamic component to the call, we can't truly define a method full name
        default
      // Function call resolved as either defined in current script or by import
      case None if maybeResolvedFunction.isDefined      => maybeResolvedFunction.get.name
      case None if PhpBuiltins.FuncNames.contains(name) =>
        // No signature/namespace for MFN for builtin functions to ensure stable names as type info improves.
        name
      // Assume name-space local function call
      case None =>
        composeMethodFullNameForCall(name)
    }
  }

  protected def isBuiltinFunc(name: String): Boolean = PhpBuiltins.FuncNames.contains(name)

  protected def createListExprCodeField(listExpr: PhpListExpr): String = {
    val name = PhpOperators.listFunc
    val args = listExpr.items.flatten
      .map {
        case PhpArrayItem(_, _ @PhpVariable(name: PhpNameExpr, _), _, _, _) => s"$$${name.name}"
        case PhpArrayItem(_, value: PhpListExpr, _, _, _)                   => createListExprCodeField(value)
        case other                                                          =>
          logger.warn(s"Invalid arg type for code field: ${other.getClass}")
          ""
      }
      .mkString(",")

    s"$name($args)"
  }
}
