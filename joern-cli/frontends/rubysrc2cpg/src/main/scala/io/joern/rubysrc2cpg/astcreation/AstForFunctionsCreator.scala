package io.joern.rubysrc2cpg.astcreation

import io.joern.rubysrc2cpg.astcreation.RubyIntermediateAst.*
import io.joern.rubysrc2cpg.datastructures.{ConstructorScope, MethodScope}
import io.joern.rubysrc2cpg.passes.Defines
import io.joern.rubysrc2cpg.passes.Defines.RubyOperators
import io.joern.x2cpg.AstNodeBuilder.{bindingNode, closureBindingNode}
import io.joern.x2cpg.{Ast, AstEdge, Defines as XDefines, ValidationMode}
import io.shiftleft.codepropertygraph.generated.nodes.*
import io.shiftleft.codepropertygraph.generated.*

import scala.collection.mutable

trait AstForFunctionsCreator(implicit withSchemaValidation: ValidationMode) { this: AstCreator =>

  /** As expressions may be discarded, we cannot store closure ASTs in the diffgraph at the point of creation. So we
    * assume every reference to this map means that the closure AST was successfully propagated.
    */
  protected val closureToRefs = mutable.Map.empty[RubyExpression, Seq[NewNode]]

  /** Creates method declaration related structures.
    * @param node
    *   the node to create the AST structure from.
    * @param isClosure
    *   if true, will generate a type decl, type ref, and method ref, as well as add the `c` modifier.
    * @return
    *   a method declaration with additional refs and types if specified.
    */
  protected def astForMethodDeclaration(
    node: RubyExpression & ProcedureDeclaration,
    isClosure: Boolean = false,
    isSingletonObjectMethod: Boolean = false,
    useSurroundingTypeFullName: Boolean = false
  ): Seq[Ast] = {
    val isInTypeDecl  = scope.surroundingAstLabel.contains(NodeTypes.TYPE_DECL)
    val isConstructor = (node.methodName == Defines.Initialize) && isInTypeDecl
    val methodName    = node.methodName

    val fullName =
      node match {
        case x: SingletonObjectMethodDeclaration =>
          computeFullName(
            s"class<<${x.baseClass.span.text}.$methodName",
            useSurroundingTypeFullName = useSurroundingTypeFullName
          )
        case _ => computeFullName(methodName, useSurroundingTypeFullName = useSurroundingTypeFullName)
      }

    val astParentType =
      if (useSurroundingTypeFullName || shouldUseSurroundingTypeFullName) Some(NodeTypes.TYPE_DECL)
      else scope.surroundingAstLabel

    val astParentFullName =
      if (useSurroundingTypeFullName || shouldUseSurroundingTypeFullName) scope.surroundingTypeFullName
      else scope.surroundingScopeFullName

    val method = methodNode(
      node = node,
      name = methodName,
      fullName = fullName,
      code = code(node),
      signature = None,
      fileName = relativeFileName,
      astParentType = astParentType,
      astParentFullName = astParentFullName
    )

    val isSurroundedByProgramScope = scope.isSurroundedByProgramScope
    if (isConstructor) scope.pushNewScope(ConstructorScope(fullName, scope.getNewProcParam))
    else scope.pushNewScope(MethodScope(fullName, scope.getNewProcParam))

    val parameterAsts =
      if (isClosure) {
        astForParameters(node.parameters)
      } else {
        val thisParameterNode = parameterInNode(
          node,
          name = Defines.Self,
          code = Defines.Self,
          index = 0,
          isVariadic = false,
          typeFullName = Option(scope.surroundingTypeFullName.getOrElse(Defines.Any)),
          evaluationStrategy = EvaluationStrategies.BY_SHARING
        )

        val thisParameterAst = Ast(thisParameterNode)
        scope.addToScope(Defines.Self, thisParameterNode)
        thisParameterAst :: astForParameters(node.parameters)
      }

    val optionalStatementList = statementListForOptionalParams(node.parameters)

    val refs = {
      val typeRef =
        if (isClosure) typeRefNode(node, s"$methodName&Proc", s"$fullName&Proc")
        else typeRefNode(node, methodName, fullName)
      List(typeRef, methodRefNode(node, methodName, fullName, fullName)).map(Ast.apply)
    }

    val methodReturn = methodReturnNode(node, Defines.Any)

    // Consider which variables are captured from the outer scope
    val stmtBlockAst = if (isClosure || isSingletonObjectMethod) {
      // create closure `self` local used for capturing
      scope
        .lookupCapturedVariable(Defines.Self)
        .collect {
          case local: NewLocal             => local.name
          case param: NewMethodParameterIn => param.name
        }
        .foreach { name =>
          val capturingLocal =
            localNode(node.body, name, name, Defines.Any, closureBindingId = Option(s"$fullName.$name"))
          scope.addToScope(capturingLocal.name, capturingLocal)
        }
      val baseStmtBlockAst = astForMethodBody(node.body, optionalStatementList)
      transformAsClosureBody(node.body, refs, baseStmtBlockAst)
    } else {
      if (methodName == Defines.TypeDeclBody) {
        val stmtList = node.body.asInstanceOf[StatementList]
        astForStatementList(StatementList(stmtList.statements ++ optionalStatementList.statements)(stmtList.span))
      } else if (methodName != Defines.Initialize) astForMethodBody(node.body, optionalStatementList)
      else astForConstructorMethodBody(node.body, optionalStatementList)
    }

    // For yield statements where there isn't an explicit proc parameter
    val anonProcParam = scope.procParamName.map { p =>
      val nextIndex =
        parameterAsts.flatMap(_.root).lastOption.map { case m: NewMethodParameterIn => m.index + 1 }.getOrElse(0)

      Ast(p.index(nextIndex))
    }

    scope.popScope()

    val methodTypeDeclAst = {
      val typeDeclNode_ = typeDeclNode(node, methodName, fullName, relativeFileName, code(node))
      astParentType.foreach(typeDeclNode_.astParentType(_))
      astParentFullName.foreach(typeDeclNode_.astParentFullName(_))
      createMethodTypeBindings(method, typeDeclNode_)
      if (isClosure) Ast(typeDeclNode_).withChild(Ast(modifierNode(node, ModifierTypes.LAMBDA))) else Ast(typeDeclNode_)
    }

    // Due to lambdas being invoked by `call()`, this additional type ref holding that member is created.
    val lambdaTypeDeclAst = if (isClosure) {
      val typeDeclNode_ = typeDeclNode(node, s"$methodName&Proc", s"$fullName&Proc", relativeFileName, code(node))
      astParentType.foreach(typeDeclNode_.astParentType(_))
      astParentFullName.foreach(typeDeclNode_.astParentFullName(_))
      Ast(typeDeclNode_)
        .withChild(
          // This member refers back to itself, as itself is the type decl bound to the respective method
          Ast(NewMember().name("call").code("call").dynamicTypeHintFullName(Seq(fullName)).typeFullName(Defines.Any))
        )
    } else Ast()

    val accessModifier =
      // Initialize is guaranteed `private` by the Ruby interpreter (we include our <body> method here)
      if (methodName == Defines.Initialize || methodName == Defines.TypeDeclBody) ModifierTypes.PRIVATE
      // <main> functions are private functions on the Object class
      else if (isSurroundedByProgramScope) ModifierTypes.PRIVATE
      // Else, use whatever modifier has been user-defined (or is default for current scope)
      else scope.visibilityForMethod(methodName).getOrElse(currentAccessModifier)
    val modifiers = mutable.Buffer(ModifierTypes.VIRTUAL, accessModifier)
    if (isClosure) modifiers.addOne(ModifierTypes.LAMBDA)
    if (isConstructor) modifiers.addOne(ModifierTypes.CONSTRUCTOR)

    val prefixMemberAst =
      if (isClosure || isSingletonObjectMethod || isSurroundedByProgramScope) {
        Ast() // program scope members are set elsewhere
      } else {
        Ast(
          memberForMethod(method, Option(NodeTypes.TYPE_DECL), astParentFullName.orElse(scope.surroundingTypeFullName))
        )
      }
    // For closures, we also want the method/type refs for upstream use
    val methodAst_ = {
      val mAst = methodAst(
        method,
        parameterAsts ++ anonProcParam,
        stmtBlockAst,
        methodReturn,
        modifiers.map(modifierNode(node, _)).toSeq
      )
      mAst
    }

    // Each of these ASTs are linked via AstLinker as per the astParent* properties
    (prefixMemberAst :: methodAst_ :: methodTypeDeclAst :: lambdaTypeDeclAst :: Nil)
      .foreach(Ast.storeInDiffGraph(_, diffGraph))
    // In the case of a closure, we expect this method to return a method ref, otherwise, we bind a pointer to a
    // method ref, e.g. self.foo = def foo(...)
    if (isClosure || isSingletonObjectMethod) refs else createMethodRefPointer(method) :: Nil
  }

  protected def astForMethodAccessModifier(node: MethodAccessModifier): Seq[Ast] = {
    val (operatorName, expr) = node match {
      case x: PrivateMethodModifier => (RubyOperators.privateClassMethod, x: RubyExpression)
      case x: PublicMethodModifier  => (RubyOperators.publicClassMethod, x: RubyExpression)
    }

    val (methodAsts, argAsts) = loweredMethodDefinitionArguments(node.arguments)
    val call                  = callNode(expr, code(expr), operatorName, operatorName, DispatchTypes.STATIC_DISPATCH)
    methodAsts :+ callAst(call, argAsts)
  }

  protected def loweredMethodDefinitionArguments(arguments: List[RubyExpression]): (Seq[Ast], List[Ast]) = {
    val methodAsts = arguments.flatMap {
      case procedure: ProcedureDeclaration => astsForProcedureDeclaration(procedure).filter(_.root.nonEmpty)
      case _                               => Nil
    }
    val argumentAsts = arguments.map {
      case procedure: ProcedureDeclaration => astForProcedureDeclarationName(procedure)
      case argument                        => astForExpression(argument)
    }
    (methodAsts, argumentAsts)
  }

  protected def astsForProcedureDeclaration(node: ProcedureDeclaration): Seq[Ast] = {
    node match {
      case method: MethodDeclaration          => astForMethodDeclaration(method)
      case method: SingletonMethodDeclaration =>
        astForSingletonMethodDeclaration(method, useSurroundingTypeAsAstParent = true)
      case method: SingletonObjectMethodDeclaration =>
        astForSingletonObjectMethodDeclaration(method)
        Nil
    }
  }

  protected def astForProcedureDeclarationName(node: ProcedureDeclaration): Ast = {
    Ast(literalNode(node, s":${node.methodName}", prefixAsCoreType(Defines.Symbol)))
  }

  private def transformAsClosureBody(originNode: RubyExpression, refs: List[Ast], baseStmtBlockAst: Ast): Ast = {
    // Determine which locals are captured
    val capturedLocalNodes = baseStmtBlockAst.nodes
      .collect { case x: NewIdentifier if x.name != Defines.Self => x }
      .distinctBy(_.name)
      .filter { i =>
        val localVar    = scope.lookupVariable(i.name)
        val capturedVar = scope.lookupCapturedVariable(i.name)
        localVar.isEmpty || capturedVar.contains(localVar.get)
      }
      .flatMap(i => scope.lookupCapturedVariable(i.name))
      .toList

    val selfLocal     = scope.lookupCapturedVariable(Defines.Self).toList
    val capturedNodes = (capturedLocalNodes ++ selfLocal).distinct

    val capturedIdentifiers = baseStmtBlockAst.nodes.collect {
      case i: NewIdentifier if capturedNodes.map(_.name).contains(i.name) => i
    }
    // Copy AST block detaching the REF nodes between parent locals/params and identifiers, with the closures' one
    val capturedBlockAst = baseStmtBlockAst.copy(refEdges = baseStmtBlockAst.refEdges.filterNot {
      case AstEdge(_: NewIdentifier, dst: NewLocal) if dst.name == Defines.Self =>
        capturedNodes.map(_.name).contains(dst.name)
      case AstEdge(_: NewIdentifier, dst: DeclarationNew) => capturedNodes.contains(dst)
      case _                                              => false
    })

    val typeRefOption = refs.flatMap(_.nodes).collectFirst { case x: NewTypeRef => x }

    val astChildren  = mutable.Buffer.empty[NewNode]
    val refEdges     = mutable.Buffer.empty[(NewNode, NewNode)]
    val captureEdges = mutable.Buffer.empty[(NewNode, NewNode)]

    createClosureBindingInformation(capturedNodes)
      .collect { case (capturedLocal, name, code, Some(closureBindingId)) =>
        val selfCapturingLocal = Option.when(name == Defines.Self)(scope.lookupSelfInCurrentScope).flatten
        val capturingLocal     = selfCapturingLocal.getOrElse(
          localNode(originNode, name, name, Defines.Any, closureBindingId = Option(closureBindingId))
        )

        val closureBinding = closureBindingNode(
          closureBindingId = closureBindingId,
          evaluationStrategy = EvaluationStrategies.BY_REFERENCE
        )

        // Create new local node for lambda, with corresponding REF edges to identifiers and closure binding
        val _refEdges =
          capturedIdentifiers.filter(_.name == name).map(i => i -> capturingLocal) :+ (closureBinding, capturedLocal)

        astChildren.addOne(capturingLocal)
        refEdges.addAll(_refEdges.toList)
        captureEdges.addAll(typeRefOption.map(typeRef => typeRef -> closureBinding).toList)
      }

    val astWithAstChildren = astChildren.foldLeft(capturedBlockAst) { case (ast, child) => ast.withChild(Ast(child)) }
    val astWithRefEdges = refEdges.foldLeft(astWithAstChildren) { case (ast, (src, dst)) => ast.withRefEdge(src, dst) }
    captureEdges.foldLeft(astWithRefEdges) { case (ast, (src, dst)) => ast.withCaptureEdge(src, dst) }
  }

  /** Creates the bindings between the method and its types. This is useful for resolving function pointers and imports.
    */
  protected def createMethodTypeBindings(method: NewMethod, typeDecl: NewTypeDecl): Unit = {
    val binding = bindingNode("", "", method.fullName)
    diffGraph.addEdge(typeDecl, binding, EdgeTypes.BINDS)
    diffGraph.addEdge(binding, method, EdgeTypes.REF)
  }

  protected def astForParameter(node: RubyExpression, index: Int): Ast = {
    node match {
      case node: (MandatoryParameter | OptionalParameter) =>
        val parameterIn = parameterInNode(
          node = node,
          name = node.name,
          code = code(node),
          index = index,
          isVariadic = false,
          evaluationStrategy = EvaluationStrategies.BY_REFERENCE,
          typeFullName = None
        )
        scope.addToScope(node.name, parameterIn)
        Ast(parameterIn)
      case node: ProcParameter =>
        val parameterIn = parameterInNode(
          node = node,
          name = node.name,
          code = code(node),
          index = index,
          isVariadic = false,
          evaluationStrategy = EvaluationStrategies.BY_REFERENCE,
          typeFullName = None
        )
        scope.setProcParam(node.name, parameterIn)
        Ast() // The proc parameter is retrieved later under method AST creation
      case node: CollectionParameter =>
        val typeFullName = node match {
          case ArrayParameter(_) => prefixAsCoreType("Array")
          case HashParameter(_)  => prefixAsCoreType("Hash")
        }
        val name        = node.name.stripPrefix("*")
        val parameterIn = parameterInNode(
          node = node,
          name = name,
          code = code(node),
          index = index,
          isVariadic = true,
          evaluationStrategy = EvaluationStrategies.BY_REFERENCE,
          typeFullName = Option(typeFullName)
        )
        scope.addToScope(name, parameterIn)
        Ast(parameterIn)
      case node: GroupedParameter =>
        val parameterIn = parameterInNode(
          node = node.tmpParam,
          name = node.name,
          code = code(node.tmpParam),
          index = index,
          isVariadic = false,
          evaluationStrategy = EvaluationStrategies.BY_REFERENCE,
          typeFullName = None
        )
        scope.addToScope(node.name, parameterIn)
        Ast(parameterIn)
      case node =>
        logger.warn(
          s"${node.getClass.getSimpleName} parameters are not supported yet: ${code(node)} ($relativeFileName), skipping"
        )
        astForUnknown(node)
    }
  }

  private def generateTextSpan(node: RubyExpression, text: String): TextSpan = {
    TextSpan(node.span.line, node.span.column, node.span.lineEnd, node.span.columnEnd, node.span.offset, text)
  }

  protected def statementForOptionalParam(node: OptionalParameter): RubyExpression = {
    val defaultExprNode = node.defaultExpression

    IfExpression(
      UnaryExpression(
        "!",
        SimpleCall(
          SimpleIdentifier(None)(generateTextSpan(defaultExprNode, "defined?")),
          List(SimpleIdentifier(None)(generateTextSpan(defaultExprNode, node.name)))
        )(generateTextSpan(defaultExprNode, s"defined?(${node.name})"))
      )(generateTextSpan(defaultExprNode, s"!defined?(${node.name})")),
      StatementList(
        List(
          SingleAssignment(
            SimpleIdentifier(None)(generateTextSpan(defaultExprNode, node.name)),
            "=",
            node.defaultExpression
          )(generateTextSpan(defaultExprNode, s"${node.name}=${node.defaultExpression.span.text}"))
        )
      )(generateTextSpan(defaultExprNode, "")),
      List.empty,
      None
    )(
      generateTextSpan(
        defaultExprNode,
        s"if !defined?(${node.name})  \t${node.name}=${node.defaultExpression.span.text}\n  end"
      )
    )
  }

  protected def astForAnonymousTypeDeclaration(node: AnonymousTypeDeclaration): Ast = {
    val updatedNode = node match {
      case x: AnonymousClassDeclaration =>
        x.copy(name = SimpleIdentifier(None)(x.span.spanStart(scope.getNewClassTmp)))(node.span)
      case x: SingletonClassDeclaration =>
        x.copy(name = SimpleIdentifier(None)(x.span.spanStart(scope.getNewClassTmp)))(node.span)
    }

    // This will link the type decl to the surrounding context via base overlays
    val Seq(typeRefAst) = astForClassDeclaration(updatedNode).take(1)

    typeRefAst.nodes
      .collectFirst { case typRef: NewTypeRef =>
        val typeIdentifier = SimpleIdentifier()(node.span.spanStart(typRef.code))
        // Takes the `Class.new` before the block starts or any other keyword
        val newSpanText = typRef.code
        astForMemberCall(MemberCall(typeIdentifier, ".", "new", List.empty)(node.span.spanStart(newSpanText)))
      }
      .getOrElse(Ast())
  }

  protected def astForSingletonMethodDeclaration(
    node: SingletonMethodDeclaration,
    useSurroundingTypeAsAstParent: Boolean = false
  ): Seq[Ast] = {
    node.target match {
      case targetNode: SingletonMethodIdentifier =>
        val fullName = computeFullName(node.methodName)

        val (astParentType, astParentFullName, thisParamCode, addEdge) = targetNode match {
          case _: SelfIdentifier if useSurroundingTypeAsAstParent && scope.isSurroundedByTypeDeclBody =>
            (Option(NodeTypes.TYPE_DECL), scope.surroundingTypeFullName, Defines.Self, false)
          case _: SelfIdentifier =>
            (scope.surroundingAstLabel, scope.surroundingScopeFullName, Defines.Self, false)
          case _: SimpleIdentifier =>
            val baseType = node.target.span.text
            scope.surroundingTypeFullName.map(_.split("[.]").last) match {
              case Some(typ) if typ == baseType =>
                (scope.surroundingAstLabel, scope.surroundingScopeFullName, baseType, false)
              case Some(typ) =>
                scope.tryResolveTypeReference(baseType) match {
                  case Some(typ) =>
                    (Option(NodeTypes.TYPE_DECL), Option(typ.name), baseType, true)
                  case None => (None, None, Defines.Self, false)
                }
              case None => (None, None, Defines.Self, false)
            }
        }

        scope.pushNewScope(MethodScope(fullName, scope.getNewProcParam))
        val method = methodNode(
          node = node,
          name = node.methodName,
          fullName = fullName,
          code = code(node),
          signature = None,
          fileName = relativeFileName
        )
        val methodTypeDecl_   = typeDeclNode(node, node.methodName, fullName, relativeFileName, code(node))
        val methodTypeDeclAst = Ast(methodTypeDecl_)

        createMethodTypeBindings(method, methodTypeDecl_)

        def asSingletonTypeFullName(fullName: String): String = {
          if (fullName.endsWith("<class>")) fullName else s"$fullName<class>"
        }

        val thisNodeTypeFullName = astParentFullName match {
          case Some(fn) => asSingletonTypeFullName(fn)
          case None     => Defines.Any
        }

        val thisNode = parameterInNode(
          node,
          name = Defines.Self,
          code = thisParamCode,
          index = 0,
          isVariadic = false,
          typeFullName = Option(thisNodeTypeFullName),
          evaluationStrategy = EvaluationStrategies.BY_SHARING
        )
        val thisParameterAst = Ast(thisNode)
        scope.addToScope(Defines.Self, thisNode)

        val parameterAsts         = thisParameterAst :: astForParameters(node.parameters)
        val optionalStatementList = statementListForOptionalParams(node.parameters)
        val stmtBlockAst          = astForMethodBody(node.body, optionalStatementList)

        val anonProcParam = scope.procParamName.map { p =>
          val nextIndex =
            parameterAsts.flatMap(_.root).lastOption.map { case m: NewMethodParameterIn => m.index + 1 }.getOrElse(0)

          Ast(p.index(nextIndex))
        }

        scope.popScope()

        astParentType.orElse(scope.surroundingAstLabel).foreach { t =>
          methodTypeDecl_.astParentType(t)
          method.astParentType(t)
        }
        astParentFullName.orElse(scope.surroundingScopeFullName).foreach { fn =>
          methodTypeDecl_.astParentFullName(fn)
          method.astParentFullName(fn)
        }

        // The member for these types refers to the singleton class
        val memberParentFullName =
          if (targetNode.isInstanceOf[SelfIdentifier] && scope.isSurroundedByTypeScope) {
            scope.surroundingTypeFullName.map(asSingletonTypeFullName).orElse(Option(XDefines.UnresolvedNamespace))
          } else {
            astParentFullName.map(asSingletonTypeFullName).orElse(Option(XDefines.UnresolvedNamespace))
          }
        val member = memberForMethod(method, Option(NodeTypes.TYPE_DECL), memberParentFullName)
        diffGraph.addNode(member)

        val _methodAst =
          methodAst(
            method,
            parameterAsts ++ anonProcParam,
            stmtBlockAst,
            methodReturnNode(node, Defines.Any),
            modifierNode(node, ModifierTypes.VIRTUAL) :: modifierNode(node, ModifierTypes.STATIC) :: modifierNode(
              node,
              scope.visibilityForMethod(node.methodName, isSingleton = true).getOrElse(currentAccessModifier)
            ) :: Nil
          )

        _methodAst :: methodTypeDeclAst :: Nil foreach (Ast.storeInDiffGraph(_, diffGraph))
        if (addEdge) Nil else createMethodRefPointer(method) :: Nil
      case targetNode =>
        logger.warn(
          s"Target node type for singleton method declarations are not supported yet: ${targetNode.text} (${targetNode.getClass.getSimpleName}), skipping"
        )
        astForUnknown(node) :: Nil
    }
  }

  private def createMethodRefPointer(method: NewMethod): Ast = {
    if (scope.isSurroundedByProgramScope) {
      val methodRefNode = Ast(
        NewMethodRef()
          .code(s"def ${method.name} (...)")
          .methodFullName(method.fullName)
          .typeFullName(method.fullName)
          .lineNumber(method.lineNumber)
          .columnNumber(method.columnNumber)
      )

      val methodRefIdent = {
        val self = NewIdentifier().name(Defines.Self).code(Defines.Self).typeFullName(Defines.Any)
        val fi   = NewFieldIdentifier()
          .code(method.name)
          .canonicalName(method.name)
          .lineNumber(method.lineNumber)
          .columnNumber(method.columnNumber)
        val fieldAccess = NewCall()
          .name(Operators.fieldAccess)
          .code(s"${Defines.Self}.${method.name}")
          .methodFullName(Operators.fieldAccess)
          .dispatchType(DispatchTypes.STATIC_DISPATCH)
          .typeFullName(Defines.Any)
        val selfAst = scope
          .lookupVariable(Defines.Self)
          .map(selfParam => Ast(self).withRefEdge(self, selfParam))
          .getOrElse(Ast(self))
        callAst(fieldAccess, Seq(selfAst, Ast(fi)))
      }

      astForAssignment(methodRefIdent, methodRefNode, method.lineNumber, method.columnNumber)
    } else {
      Ast()
    }
  }

  private def astForParameters(parameters: List[RubyExpression]): List[Ast] = {
    parameters.zipWithIndex.map { case (parameterNode, index) =>
      astForParameter(parameterNode, index + 1)
    }
  }

  private def statementListForOptionalParams(params: List[RubyExpression]): StatementList = {
    StatementList(
      params
        .collect { case x: OptionalParameter =>
          x
        }
        .map(statementForOptionalParam)
    )(TextSpan(None, None, None, None, None, ""))
  }

  private def astForMethodBody(
    body: RubyExpression,
    optionalStatementList: StatementList,
    returnLastExpression: Boolean = true
  ): Ast = {
    if (this.parseLevel == AstParseLevel.SIGNATURES) {
      Ast()
    } else {
      body match {
        case stmtList: StatementList =>
          val combinedStmtList =
            StatementList(optionalStatementList.statements ++ stmtList.statements)(stmtList.span)
          if (returnLastExpression) astForStatementListReturningLastExpression(combinedStmtList)
          else astForStatementList(combinedStmtList)
        case rescueExpr: RescueExpression =>
          astForRescueExpression(rescueExpr)
        case _: (StaticLiteral | BinaryExpression | SingleAssignment | SimpleIdentifier | ArrayLiteral | HashLiteral |
              SimpleCall | MemberAccess | MemberCall) =>
          val combinedStmtList =
            StatementList(optionalStatementList.statements ++ List(body))(body.span)
          if (returnLastExpression) astForStatementListReturningLastExpression(combinedStmtList)
          else astForStatementList(combinedStmtList)
        case body =>
          logger.warn(
            s"Non-linear method bodies are not supported yet: ${body.text} (${body.getClass.getSimpleName}) ($relativeFileName), skipping"
          )
          astForUnknown(body)
      }
    }
  }

  private def astForConstructorMethodBody(body: RubyExpression, optionalStatementList: StatementList): Ast = {
    if (this.parseLevel == AstParseLevel.SIGNATURES) {
      Ast()
    } else {
      body match {
        case stmtList: StatementList =>
          astForStatementList(StatementList(optionalStatementList.statements ++ stmtList.statements)(stmtList.span))
        case _: (StaticLiteral | BinaryExpression | SingleAssignment | SimpleIdentifier | ArrayLiteral | HashLiteral |
              SimpleCall | MemberAccess | MemberCall) =>
          astForStatementList(StatementList(optionalStatementList.statements ++ List(body))(body.span))
        case body =>
          logger.warn(
            s"Non-linear method bodies are not supported yet: ${body.text} (${body.getClass.getSimpleName}) ($relativeFileName), skipping"
          )
          astForUnknown(body)
      }
    }
  }

  private val accessModifierStack: mutable.Stack[String] = mutable.Stack.empty

  protected def currentAccessModifier: String = {
    accessModifierStack.headOption.getOrElse(ModifierTypes.PUBLIC)
  }

  protected def pushAccessModifier(name: String): Unit = {
    accessModifierStack.push(name)
  }

  protected def popAccessModifier(): Unit = {
    if (accessModifierStack.nonEmpty) accessModifierStack.pop()
  }

  private def shouldUseSurroundingTypeFullName: Boolean = {
    val inBodyMethodScope =
      scope.surroundingScopeFullName.exists(x => x.split("[.]").takeRight(1).contains(Defines.TypeDeclBody))

    scope.surroundingAstLabel match {
      case Some(NodeTypes.METHOD) => inBodyMethodScope
      case _                      => false
    }
  }

  private def createClosureBindingInformation(
    capturedNodes: List[DeclarationNew]
  ): List[(DeclarationNew, String, String, Option[String])] = {
    capturedNodes
      .collect {
        case local: NewLocal =>
          val closureBindingId = scope.variableScopeFullName(local.name).map(x => s"$x.${local.name}")
          (local, local.name, local.code, closureBindingId)
        case param: NewMethodParameterIn =>
          val closureBindingId = scope.variableScopeFullName(param.name).map(x => s"$x.${param.name}")
          (param, param.name, param.code, closureBindingId)
      }
  }
}
