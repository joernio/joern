package io.joern.c2cpg.astcreation

import io.joern.c2cpg.passes.FunctionDeclNodePass
import io.joern.x2cpg.Ast
import io.joern.x2cpg.datastructures.Stack.*
import io.joern.x2cpg.datastructures.VariableScopeManager
import io.shiftleft.codepropertygraph.generated.*
import io.shiftleft.codepropertygraph.generated.nodes.*
import org.eclipse.cdt.core.dom.ast.*
import org.eclipse.cdt.core.dom.ast.cpp.*
import org.eclipse.cdt.core.dom.ast.cpp.ICPPASTLambdaExpression.CaptureDefault
import org.eclipse.cdt.core.dom.ast.gnu.c.ICASTKnRFunctionDeclarator
import org.eclipse.cdt.internal.core.dom.parser.c.{CASTFunctionDeclarator, CASTParameterDeclaration, CVariable}
import org.eclipse.cdt.internal.core.dom.parser.cpp.*
import org.eclipse.cdt.internal.core.model.ASTStringUtil

import scala.annotation.tailrec
import scala.collection.mutable
import scala.util.Try

trait AstForFunctionsCreator { this: AstCreator =>

  import FullNameProvider.*

  final protected def parameters(functionNode: IASTNode): Seq[IASTNode] = {
    @scala.annotation.tailrec
    def collect(node: IASTNode, acc: Vector[IASTNode]): Vector[IASTNode] = node match {
      case arr: IASTArrayDeclarator        => collect(arr.getNestedDeclarator, acc)
      case decl: CPPASTFunctionDeclarator  => collect(decl.getNestedDeclarator, acc ++ decl.getParameters.toIndexedSeq)
      case decl: CASTFunctionDeclarator    => collect(decl.getNestedDeclarator, acc ++ decl.getParameters.toIndexedSeq)
      case defn: IASTFunctionDefinition    => collect(defn.getDeclarator, acc)
      case lambda: ICPPASTLambdaExpression => collect(lambda.getDeclarator, acc)
      case knr: ICASTKnRFunctionDeclarator => acc ++ knr.getParameterDeclarations.toIndexedSeq
      case _: IASTDeclarator               => acc
      case other if other != null          => notHandledYet(other); acc
      case null                            => acc
    }
    collect(functionNode, Vector.empty)
  }

  @tailrec
  final protected def isVariadic(functionNode: IASTNode): Boolean = functionNode match {
    case decl: CPPASTFunctionDeclarator             => decl.takesVarArgs()
    case decl: CASTFunctionDeclarator               => decl.takesVarArgs()
    case functionDefinition: IASTFunctionDefinition => isVariadic(functionDefinition.getDeclarator)
    case lambdaExpression: ICPPASTLambdaExpression  => isVariadic(lambdaExpression.getDeclarator)
    case _                                          => false
  }

  protected def astForFunctionDeclarator(funcDecl: IASTFunctionDeclarator): Ast = {
    safeGetBinding(funcDecl.getName) match {
      case Some(_: IFunction) =>
        val MethodFullNameInfo(name, fullName, signature, returnType) = methodFullNameInfo(funcDecl)
        val codeString                                                = code(funcDecl.getParent)
        val filename                                                  = fileName(funcDecl)

        val parameterNodeInfos = thisForCPPFunctions(funcDecl) ++ withIndex(parameters(funcDecl)) { (p, i) =>
          parameterNodeInfo(p, i)
        }
        val variadicParams = variadicParamsForCPPFunctionFromInfo(funcDecl, parameterNodeInfos)

        val (astParentType, astParentFullName) = methodDeclarationParentInfo()
        val methodInfo                         = FunctionDeclNodePass.MethodInfo(
          name,
          code = codeString,
          fileName = filename,
          returnType = registerType(returnType),
          astParentType = astParentType,
          astParentFullName = astParentFullName,
          lineNumber = line(funcDecl),
          columnNumber = column(funcDecl),
          lineNumberEnd = lineEnd(funcDecl),
          columnNumberEnd = columnEnd(funcDecl),
          signature = signature,
          offset(funcDecl),
          parameter = parameterNodeInfos ++ variadicParams,
          modifier = modifierFor(funcDecl).map(_.modifierType),
          isExternal = false
        )
        registerMethodDeclaration(fullName, methodInfo)
        registerOverriddenMethods(fullName, funcDecl.getName)
        Ast()
      case Some(variable: (CVariable | CPPVariable)) =>
        val name       = shortName(funcDecl)
        val tpe        = safeCdtCall(safeGetType(variable.getType)).getOrElse(Defines.Any)
        val codeString = code(funcDecl.getParent)
        val node       = localNode(funcDecl, name, codeString, registerType(tpe))
        scope.addVariable(name, node, tpe, VariableScopeManager.ScopeType.BlockScope)
        Ast(node)
      case Some(field: IField) =>
        // TODO create a member for the field
        // We get here a least for function pointer member declarations in classes like:
        // class A {
        //   public:
        //     void (*foo)(int);
        // };
        Ast()
      case Some(typeDef: ITypedef) =>
        // TODO handle typeDecl for now we just ignore this.
        Ast()
      case _ =>
        notHandledYet(funcDecl)
    }

  }

  protected def astForFunctionDefinition(funcDef: IASTFunctionDefinition): Ast = {
    val filename                                                  = fileName(funcDef)
    val MethodFullNameInfo(name, fullName, signature, returnType) = methodFullNameInfo(funcDef)
    registerMethodDefinition(fullName)
    registerOverriddenMethods(fullName, funcDef.getDeclarator.getName)
    val isConstructor                 = bindsToConstructor(funcDef) && fullName.contains(s".$name:")
    val shouldCreateFunctionReference = typeRefIdStack.headOption.isEmpty
    val methodRefNode_                = if (!shouldCreateFunctionReference) { None }
    else { Option(methodRefNode(funcDef, name, fullName, fullName)) }

    val codeString       = code(funcDef)
    val methodBlockNode  = blockNode(funcDef)
    val methodNode_      = methodNode(funcDef, name, codeString, fullName, Some(signature), filename)
    val capturingRefNode = if (shouldCreateFunctionReference) { methodRefNode_ }
    else { typeRefIdStack.headOption }

    methodAstParentStack.push(methodNode_)
    scope.pushNewMethodScope(fullName, name, methodBlockNode, capturingRefNode)

    val implicitThisParam = thisForCPPFunctions(funcDef).map { thisParam =>
      val parameterNode = parameterInNode(
        funcDef,
        thisParam.name,
        thisParam.code,
        thisParam.index,
        thisParam.isVariadic,
        thisParam.evaluationStrategy,
        thisParam.typeFullName
      )
      scope.addVariable(
        thisParam.name,
        parameterNode,
        thisParam.typeFullName,
        VariableScopeManager.ScopeType.MethodScope
      )
      parameterNode
    }
    val parameterNodes = implicitThisParam ++ withIndex(parameters(funcDef)) { (p, i) =>
      parameterNode(p, i)
    }
    val variadicParams = variadicParamsForCPPFunctionFromParam(funcDef, parameterNodes).map { param =>
      parameterInNode(
        funcDef,
        param.name,
        param.code,
        param.index,
        param.isVariadic,
        param.evaluationStrategy,
        param.typeFullName
      )
    }

    val methodBodyAst = astForMethodBody(Option(funcDef.getBody), methodBlockNode, memberInitializations(funcDef))

    scope.popScope()
    methodAstParentStack.pop()

    val astForMethod = methodAstWithAnnotations(
      methodNode_,
      (parameterNodes ++ variadicParams).map(Ast(_)),
      methodBodyAst,
      methodReturnNode(funcDef, registerType(returnType)),
      modifiers = modifierFor(funcDef),
      annotations = astsForAttributes(funcDef)
    )

    methodRefNode_ match {
      case Some(ref) =>
        createFunctionTypeAndTypeDecl(funcDef, methodNode_)
        Ast.storeInDiffGraph(astForMethod, diffGraph)
        if (isConstructor) {
          methodNode_.astParentType = TypeDecl.Label
          methodNode_.astParentFullName = fullName.substring(0, fullName.lastIndexOf(s".$name:"))
        } else {
          diffGraph.addEdge(methodAstParentStack.head, methodNode_, EdgeTypes.AST)
        }
        Ast(ref)
      case None =>
        val bindingAst = createFunctionBinding(methodNode_)
        astForMethod.merge(bindingAst)
    }
  }

  protected def astForLambdaExpression(lambdaExpression: ICPPASTLambdaExpression): Ast = {
    val (lambdaMethodNode, lambdaMethodRef) = createAndPushLambdaMethod(lambdaExpression)
    createAndPushLambdaTypeDecl(lambdaExpression, lambdaMethodNode)
    Ast(lambdaMethodRef)
  }

  private def methodDeclarationParentInfo(): (String, String) = {
    methodAstParentStack.collectFirst { case t: NewTypeDecl => (t.label, t.fullName) }.getOrElse {
      (methodAstParentStack.head.label, methodAstParentStack.head.properties("FULL_NAME").toString)
    }
  }

  protected def createFunctionBinding(method: NewMethod): Ast = {
    val parentNode: NewTypeDecl = methodAstParentStack.collectFirst { case t: NewTypeDecl => t }.get
    method.astParentFullName = parentNode.fullName
    method.astParentType = parentNode.label
    val functionBinding = NewBinding().name(method.name).methodFullName(method.fullName).signature(method.signature)
    Ast(functionBinding).withBindsEdge(parentNode, functionBinding).withRefEdge(functionBinding, method)
  }

  private def createFunctionTypeAndTypeDecl(funcDef: IASTFunctionDefinition, methodNode: NewMethod): Unit = {
    registerType(methodNode.fullName)
    val (astParentType, astParentFullName) = methodDeclarationParentInfo()
    val methodTypeDeclNode                 = typeDeclNode(
      funcDef,
      methodNode.name,
      methodNode.fullName,
      methodNode.filename,
      methodNode.fullName,
      astParentType,
      astParentFullName
    )

    methodNode.astParentFullName = astParentFullName
    methodNode.astParentType = astParentType

    val functionBinding = NewBinding()
      .name(methodNode.name)
      .methodFullName(methodNode.fullName)
      .signature(methodNode.signature)

    val functionBindAst = Ast(functionBinding)
      .withBindsEdge(methodTypeDeclNode, functionBinding)
      .withRefEdge(functionBinding, methodNode)

    Ast.storeInDiffGraph(Ast(methodTypeDeclNode), diffGraph)
    Ast.storeInDiffGraph(functionBindAst, diffGraph)
  }

  private def staticModifierFor(
    node: IASTNode,
    declSpecifier: IASTDeclSpecifier,
    syntaxNode: IASTNode
  ): List[NewModifier] = {
    // getSyntax is only the first token of the node, so an equality check is exact here
    val isStatic =
      hasStorageClass(
        declSpecifier,
        IASTDeclSpecifier.sc_static,
        Try(syntaxNode.getSyntax.getImage == "static").getOrElse(false)
      )
    if (isStatic) {
      List(modifierNode(node, ModifierTypes.STATIC))
    } else Nil
  }

  /** True if the exception specification of this declarator says the function cannot throw.
    *
    * `ICPPASTFunctionDeclarator.getNoexceptEvaluation` already folds every spelling into one evaluation: `noexcept`,
    * `noexcept(true)` and the deprecated `throw()` all yield a constant `true`, `noexcept(false)` yields a constant
    * `false`, and neither a `throw(E)` nor an absent specification yields anything. A condition that is not a constant
    * expression - a dependent `noexcept(noexcept(T(x)))` on an uninstantiated template, which CDT reports as
    * type-dependent and still assigns a value of 1 - is treated as unknown, i.e. as possibly throwing.
    */
  private def isNoExcept(declarator: IASTFunctionDeclarator): Boolean = declarator match {
    case cppDeclarator: ICPPASTFunctionDeclarator =>
      safeCdtCall(cppDeclarator.getNoexceptEvaluation)
        .filter(evaluation => safeCdtCall(evaluation.isConstantExpression).getOrElse(false))
        .flatMap(evaluation => safeCdtCall(evaluation.getValue))
        .flatMap(value => safeCdtCall(value.numberValue()))
        .exists(_.longValue() != 0L)
    case _ => false
  }

  private def noExceptModifierFor(node: IASTNode, declarator: IASTFunctionDeclarator): List[NewModifier] = {
    Option.when(isNoExcept(declarator))(modifierNode(node, Defines.NoExceptModifier)).toList
  }

  /** [class.access.general]/3: members of a `class` are private by default, members of a `struct` or `union` public. A
    * name that does not bind to a class member carries no access specifier.
    */
  protected def accessModifierTypeFor(name: IASTName): Option[String] = {
    safeGetBinding(name).collect { case member: ICPPMember => member.getVisibility }.map {
      case ICPPMember.v_private   => ModifierTypes.PRIVATE
      case ICPPMember.v_protected => ModifierTypes.PROTECTED
      case _                      => ModifierTypes.PUBLIC
    }
  }

  /** Records the member functions that CDT finds the member function of the given full name overrides
    * ([class.virtual]/2), each by the full name of its METHOD, or that CDT cannot find them. CDT matches an override by
    * name, parameter types and cv-qualifiers, and its return type may differ (a covariant one). It does not compare
    * ref-qualifiers, so a pair whose ref-qualifiers differ is left out. An override of a member of a class template's
    * instance overrides the member of the class template, which is the METHOD.
    *
    * CDT cannot find them where the binding does not resolve, where a base of the class or of one of its bases does not
    * resolve or depends on a template parameter, and where the class is a template or is nested in one.
    */
  private def registerOverriddenMethods(fullName: String, name: IASTName): Unit = {
    safeGetBinding(name) match {
      case Some(_: ICPPConstructor) =>
      case Some(method: ICPPMethod) =>
        val overridden =
          if (overridesFound(method)) {
            safeCdtCall(ClassTypeHelper.findOverridden(method)).map(_.toList.filter(sameRefQualifier(method, _)))
          } else { None }
        val fullNames = overridden.map(_.map(overriddenFullName))
        fullNames match {
          case Some(names) if names.forall(_.isDefined) =>
            accumulator.registerOverriddenMethods(fullName, names.flatten)
          case _ =>
            accumulator.registerOverridesUnknown(fullName)
        }
      case Some(_: IProblemBinding) if name.isInstanceOf[ICPPASTQualifiedName] =>
        accumulator.registerOverridesUnknown(fullName)
      case _ =>
    }
  }

  private def overridesFound(method: ICPPMethod): Boolean = {
    def inTemplate(binding: IBinding): Boolean = binding match {
      case null                                                            => false
      case _: (ICPPClassTemplate | ICPPClassTemplatePartialSpecialization) => true
      case other => inTemplate(safeCdtCall(other.getOwner).orNull)
    }
    val visited                                         = mutable.Set.empty[ICPPClassType]
    def basesResolve(classType: ICPPClassType): Boolean =
      !visited.add(classType) || safeCdtCall(classType.getBases).exists(_.forall { base =>
        safeCdtCall(base.getBaseClass) match {
          case Some(_: (IProblemBinding | ICPPUnknownBinding)) => false
          case Some(baseClass: ICPPClassType)                  => basesResolve(baseClass)
          case _                                               => false
        }
      })
    safeCdtCall(method.getClassOwner).exists(owner => !inTemplate(owner) && basesResolve(owner))
  }

  private def sameRefQualifier(method: ICPPMethod, overridden: ICPPMethod): Boolean = {
    (safeCdtCall(method.getType), safeCdtCall(overridden.getType)) match {
      case (Some(methodType), Some(overriddenType)) =>
        methodType.hasRefQualifier == overriddenType.hasRefQualifier &&
        methodType.isRValueReference == overriddenType.isRValueReference
      case _ => false
    }
  }

  /** Returns the full name of the METHOD of the given member function: the one its definition, or else its first
    * declaration, has. For a member of a class template's instance, that is the member of the class template.
    */
  private def overriddenFullName(method: ICPPMethod): Option[String] = {
    @tailrec
    def declared(binding: IBinding): IBinding = binding match {
      case specialization: ICPPSpecialization =>
        safeCdtCall(specialization.getSpecializedBinding) match {
          case Some(specialized) if specialized != binding => declared(specialized)
          case _                                           => binding
        }
      case other => other
    }
    @tailrec
    def methodLike(node: IASTNode): Option[MethodLike] = node match {
      case null                                                                                            => None
      case declarator: IASTFunctionDeclarator if declarator.getParent.isInstanceOf[IASTFunctionDefinition] =>
        Some(declarator.getParent.asInstanceOf[IASTFunctionDefinition])
      case declarator: IASTFunctionDeclarator         => Some(declarator)
      case _: (IASTDeclaration | IASTTranslationUnit) => None
      case other                                      => methodLike(other.getParent)
    }
    declared(method) match {
      case binding: ICPPInternalBinding =>
        val names = Option(binding.getDefinition).toList ++ Option(binding.getDeclarations).toList.flatten
        names.iterator.flatMap(methodLike).nextOption().map(methodFullNameInfo(_).fullName)
      case _ => None
    }
  }

  /** On a member function the modifier states [class.virtual] virtuality. On a lambda method it marks a method reached
    * through a BINDING rather than a direct CALL, which is a separate CPG convention.
    */
  private def isVirtualMethod(name: IASTName): Boolean = {
    safeGetBinding(name).collect { case method: ICPPMethod => method }.exists(isVirtual)
  }

  private def virtualModifierFor(node: IASTNode, name: IASTName): List[NewModifier] = {
    Option.when(isVirtualMethod(name))(modifierNode(node, ModifierTypes.VIRTUAL)).toList
  }

  /** [class.virtual] A final virtual function cannot be overridden in a derived class, so a call that resolves to it
    * needs no further dispatch lookup. Read from the binding rather than from the declarator, because a definition
    * written out of line carries the specifier on its in-class declaration and not on itself.
    */
  private def isFinalMethod(name: IASTName): Boolean = {
    safeGetBinding(name).collect { case method: ICPPMethod => method }.exists(_.isFinal)
  }

  private def finalModifierFor(node: IASTNode, name: IASTName): List[NewModifier] = {
    Option.when(isFinalMethod(name))(modifierNode(node, ModifierTypes.FINAL)).toList
  }

  /** [class.abstract]/2: a virtual member function declared with a pure-specifier is pure virtual, and its class is
    * abstract. Such a function need be defined only if it is called with the qualified-id syntax, so it usually has no
    * definition, but the modifier does not state that the method has no body.
    *
    * Read from the binding rather than from the declarator, because a pure virtual function may still be defined out of
    * line, and that definition's own declarator carries no pure-specifier.
    */
  private def isAbstractMethod(name: IASTName): Boolean = {
    safeGetBinding(name).collect { case method: ICPPMethod => method }.exists(_.isPureVirtual)
  }

  private def abstractModifierFor(node: IASTNode, name: IASTName): List[NewModifier] = {
    Option.when(isAbstractMethod(name))(modifierNode(node, ModifierTypes.ABSTRACT)).toList
  }

  /** A C++ attribute states intent that nothing else in the graph records: `[[nodiscard]]` on a function whose result
    * must be checked, `[[deprecated]]` on one that should no longer be called. A scoped attribute keeps its scope in
    * the full name, separated by a single dot as every other full name in this frontend is, so `[[gnu::always_inline]]`
    * is named `always_inline` with full name `gnu.always_inline`. That lets a query select a vendor namespace without
    * reading the code string.
    *
    * The parameter is an `IASTNode` rather than an `IASTAttributeOwner` because `IASTFunctionDefinition` does not
    * extend that interface even though the node CDT builds for a function definition implements it.
    */
  private def astsForAttributes(node: IASTNode): Seq[Ast] = {
    val attributes = node match {
      case owner: IASTAttributeOwner =>
        Option(owner.getAttributeSpecifiers).toSeq.flatten.flatMap {
          case attributeList: IASTAttributeList => Option(attributeList.getAttributes).toSeq.flatten
          case _                                => Seq.empty
        }
      case _ => Seq.empty
    }
    attributes.map { attribute =>
      val attributeName = new String(attribute.getName)
      val scope         = attribute match {
        case cppAttribute: ICPPASTAttribute =>
          Option(cppAttribute.getScope).map(scopeName => new String(scopeName)).filter(_.nonEmpty)
        case _ => None
      }
      val fullName = scope.fold(attributeName)(scopeName => s"$scopeName.$attributeName")
      annotationAst(annotationNode(attribute, code(attribute), attributeName, fullName), Nil)
    }
  }

  private def modifierFor(funcDef: IASTFunctionDefinition): List[NewModifier] = {
    val constructorModifier =
      Option.when(bindsToConstructor(funcDef))(modifierNode(funcDef, ModifierTypes.CONSTRUCTOR)).toList
    val accessModifier = accessModifierTypeFor(funcDef.getDeclarator.getName)
      .map(modifierNode(funcDef, _))
      .toList
    val definitionModifier = funcDef match {
      case cppFuncDef: ICPPASTFunctionDefinition if cppFuncDef.isDeleted =>
        List(modifierNode(funcDef, Defines.ModifierDeleted))
      case cppFuncDef: ICPPASTFunctionDefinition if cppFuncDef.isDefaulted =>
        List(modifierNode(funcDef, Defines.ModifierDefaulted))
      case _ => Nil
    }
    val staticModifier   = Try(staticModifierFor(funcDef, funcDef.getDeclSpecifier, funcDef)).getOrElse(Nil)
    val virtualModifier  = virtualModifierFor(funcDef, funcDef.getDeclarator.getName)
    val abstractModifier = abstractModifierFor(funcDef, funcDef.getDeclarator.getName)
    val finalModifier    = finalModifierFor(funcDef, funcDef.getDeclarator.getName)
    constructorModifier ++ accessModifier ++ definitionModifier ++ staticModifier ++ virtualModifier ++
      abstractModifier ++ finalModifier ++ noExceptModifierFor(funcDef, funcDef.getDeclarator)
  }

  private def modifierFor(funcDecl: IASTFunctionDeclarator): List[NewModifier] = {
    val constructorModifier =
      Option.when(bindsToConstructor(funcDecl))(modifierNode(funcDecl, ModifierTypes.CONSTRUCTOR)).toList
    val accessModifier = accessModifierTypeFor(funcDecl.getName).map(modifierNode(funcDecl, _)).toList
    val staticModifier = Try(funcDecl.getParent match {
      case declaration: IASTSimpleDeclaration => staticModifierFor(funcDecl, declaration.getDeclSpecifier, declaration)
      case definition: IASTFunctionDefinition => staticModifierFor(funcDecl, definition.getDeclSpecifier, definition)
      case _                                  => Nil
    }).getOrElse(Nil)
    val virtualModifier  = virtualModifierFor(funcDecl, funcDecl.getName)
    val abstractModifier = abstractModifierFor(funcDecl, funcDecl.getName)
    val finalModifier    = finalModifierFor(funcDecl, funcDecl.getName)
    constructorModifier ++ accessModifier ++ staticModifier ++ virtualModifier ++ abstractModifier ++
      finalModifier ++ noExceptModifierFor(funcDecl, funcDecl)
  }

  private def syntheticThisAccess(ident: IASTName, identifierName: String): Ast = {
    val tpe = safeCdtCall(ident.getBinding) match {
      case Some(f: CPPField) => safeCdtCall(safeGetType(f.getType)).getOrElse(Defines.Any)
      case _                 => typeFor(ident)
    }
    scope.lookupVariable(Defines.This) match {
      case Some((_, thisTpe)) =>
        val op             = Operators.indirectFieldAccess
        val code           = s"${Defines.This}->$identifierName"
        val thisIdentifier = identifierNode(ident, Defines.This, Defines.This, thisTpe)
        scope.addVariableReference(Defines.This, thisIdentifier, thisTpe, EvaluationStrategies.BY_SHARING)
        val member = fieldIdentifierNode(ident, identifierName, identifierName)
        // A field access is typed with the type of the field. `thisTpe` is the type of the pointer it
        // is read through, i.e. the type of the enclosing class.
        val ma = callNode(ident, code, op, op, DispatchTypes.STATIC_DISPATCH, None, Some(registerType(tpe)))
        callAst(ma, Seq(Ast(thisIdentifier), Ast(member)))
      case None =>
        val idNode = identifierNode(ident, identifierName, identifierName, tpe)
        scope.addVariableReference(identifierName, idNode, tpe, EvaluationStrategies.BY_REFERENCE)
        Ast(idNode)
    }
  }

  /** The type a member-initializer-id names, if it names a class type at all.
    *
    * CDT resolves the id of `Base(x, y)` and the id of `ns::Base(x, y)` to the same binding, so the binding, and not
    * the spelling of the id, is what tells a base-class or delegating constructor invocation apart from the
    * initialization of a data member.
    */
  private def constructorInvocationTypeFullName(memberInitializerId: IASTName): Option[String] = {
    val boundClassType = safeGetBinding(memberInitializerId).flatMap {
      case classType: ICPPClassType     => Option(classType)
      case constructor: ICPPConstructor =>
        safeCdtCall(constructor.getOwner).collect { case owner: ICPPClassType => owner }
      case typedef: ITypedef => safeCdtCall(typedef.getType).collect { case aliased: ICPPClassType => aliased }
      case _                 => None
    }
    boundClassType
      .flatMap(classType => safeCdtCall(classType.getQualifiedName.mkString(".")))
      .map(qualifiedName => stripTemplateTags(replaceQualifiedNameSeparator(qualifiedName)))
  }

  private def isConstructorInvocation(memberInitializerId: IASTName): Boolean = {
    // A qualified id names a class type even where it does not resolve, e.g. in an uninstantiated template.
    memberInitializerId.isInstanceOf[ICPPASTQualifiedName] ||
    constructorInvocationTypeFullName(memberInitializerId).isDefined
  }

  /** A base-class or delegating constructor initializer constructs a subobject of `this`. It must not allocate a
    * temporary to construct into, as `constructorInvocationBlockAst` does for a constructor call in an expression.
    */
  private def chainedConstructorInvocationAst(
    init: ICPPASTConstructorChainInitializer,
    typeFullName: String,
    fullName: String,
    signature: String,
    constructorCallCode: String,
    args: List[Ast]
  ): Ast = {
    val constructorCallNode = callNode(
      init,
      constructorCallCode,
      typeFullName,
      fullName,
      DispatchTypes.STATIC_DISPATCH,
      Some(signature),
      Some(registerType(Defines.Void))
    )
    val receiverAst = scope.lookupVariable(Defines.This).map { case (_, thisTpe) =>
      val thisIdentifier = identifierNode(init, Defines.This, Defines.This, thisTpe)
      scope.addVariableReference(Defines.This, thisIdentifier, thisTpe, EvaluationStrategies.BY_SHARING)
      Ast(thisIdentifier)
    }
    createCallAst(constructorCallNode, args, base = receiverAst)
  }

  private def astForICPPASTConstructorChainInitializer(init: ICPPASTConstructorChainInitializer): Ast = {
    init.getInitializer match {
      case l: IASTInitializerList if l.getClauses == null || l.getClauses.isEmpty || l.getClauses.forall(_ == null) =>
        val leftAst = syntheticThisAccess(init.getMemberInitializerId, nameForIdentifier(init.getMemberInitializerId))
        // TODO: figure out the actual initialization (as it depends of the type).
        val rightAst = Ast(unknownNode(init, code(l)))
        val op       = Operators.assignment
        val leftCode =
          leftAst.root.collect { case expr: ExpressionNew => expr.code }.getOrElse(code(init.getMemberInitializerId))
        val rightCode      = code(l)
        val codeString     = s"$leftCode = $rightCode"
        val assignmentCall =
          callNode(init, codeString, op, op, DispatchTypes.STATIC_DISPATCH, None, Some(registerType(Defines.Void)))
        callAst(assignmentCall, List(leftAst, rightAst))
      case c: ICPPASTConstructorInitializer if isConstructorInvocation(init.getMemberInitializerId) =>
        val memberInitializerId = init.getMemberInitializerId
        val constructorCallName = shortName(memberInitializerId)
        val typeFullName        =
          constructorInvocationTypeFullName(memberInitializerId).getOrElse(fullName(memberInitializerId))
        val signature           = s"${Defines.Void}(${initializerSignature(c)})"
        val fullNameWithSig     = s"$typeFullName.$constructorCallName:$signature"
        val constructorCallCode = code(init)
        val args                = astsForConstructorInitializer(c)
        chainedConstructorInvocationAst(init, typeFullName, fullNameWithSig, signature, constructorCallCode, args)
      case _ =>
        val leftAst  = syntheticThisAccess(init.getMemberInitializerId, nameForIdentifier(init.getMemberInitializerId))
        val rightAst = init.getInitializer match {
          case l: IASTInitializerList           => astForNode(l.getClauses.head)
          case c: ICPPASTConstructorInitializer => c.getArguments.headOption.map(astForNode).getOrElse(Ast())
          case _                                =>
            val name   = nameForIdentifier(init.getMemberInitializerId)
            val tpe    = registerType(typeFor(init.getMemberInitializerId))
            val idNode = identifierNode(init.getMemberInitializerId, name, name, tpe)
            scope.addVariableReference(name, idNode, tpe, EvaluationStrategies.BY_REFERENCE)
            Ast(idNode)
        }
        val op       = Operators.assignment
        val leftCode =
          leftAst.root.collect { case expr: ExpressionNew => expr.code }.getOrElse(code(init.getMemberInitializerId))
        val rightCode =
          rightAst.root.collect { case expr: ExpressionNew => expr.code }.getOrElse(code(init.getInitializer))

        val codeString     = s"$leftCode = $rightCode"
        val assignmentCall =
          callNode(init, codeString, op, op, DispatchTypes.STATIC_DISPATCH, None, Some(registerType(Defines.Void)))
        callAst(assignmentCall, List(leftAst, rightAst))
    }
  }

  private def memberInitializations(func: IASTNode): Seq[ICPPASTConstructorChainInitializer] = {
    func match {
      case f: ICPPASTFunctionDefinition => f.getMemberInitializers.toIndexedSeq
      case _                            => Seq.empty
    }
  }

  /** [dcl.fct]: an ellipsis is not a parameter-declaration and has no type of its own. It is modelled as a parameter
    * node all the same, so that `isVariadic` and variadic argument absorption have something to find. It may stand
    * alone, as in `int f(...)`, where no preceding parameter exists to take an index, an evaluation strategy or a
    * position from; the implicit `this` of a member function does not count as one.
    */
  private def ellipsisParameter(
    index: Int,
    evaluationStrategy: String,
    lineNumber: Option[Int],
    columnNumber: Option[Int]
  ): FunctionDeclNodePass.ParameterInfo = {
    new FunctionDeclNodePass.ParameterInfo(
      s"<param>$index",
      s"<param>$index...",
      index,
      true,
      evaluationStrategy,
      lineNumber,
      columnNumber,
      Defines.Any
    )
  }

  private def variadicParamsForCPPFunctionFromInfo(
    func: IASTNode,
    otherParams: Seq[FunctionDeclNodePass.ParameterInfo]
  ): Seq[FunctionDeclNodePass.ParameterInfo] = {
    val precedingParam =
      otherParams.find(param => param.isVariadic && !param.code.contains(s"... ${param.name}")) match {
        case Some(param)           => Some(param)
        case _ if isVariadic(func) => otherParams.filter(_.index > 0).lastOption
        case _                     => None
      }
    precedingParam match {
      case Some(param) =>
        param.isVariadic = false
        Seq(ellipsisParameter(param.index + 1, param.evaluationStrategy, param.lineNumber, param.columnNumber))
      case None if isVariadic(func) =>
        Seq(ellipsisParameter(1, EvaluationStrategies.BY_VALUE, line(func), column(func)))
      case None => Seq.empty
    }
  }

  private def variadicParamsForCPPFunctionFromParam(
    func: IASTNode,
    otherParams: Seq[NewMethodParameterIn]
  ): Seq[FunctionDeclNodePass.ParameterInfo] = {
    val precedingParam =
      otherParams.find(param => param.isVariadic && !param.code.contains(s"... ${param.name}")) match {
        case Some(param)           => Some(param)
        case _ if isVariadic(func) => otherParams.filter(_.index > 0).lastOption
        case _                     => None
      }
    precedingParam match {
      case Some(param) =>
        param.isVariadic = false
        Seq(ellipsisParameter(param.index + 1, param.evaluationStrategy, param.lineNumber, param.columnNumber))
      case None if isVariadic(func) =>
        Seq(ellipsisParameter(1, EvaluationStrategies.BY_VALUE, line(func), column(func)))
      case None => Seq.empty
    }
  }

  private def thisForCPPFunctions(func: IASTNode): Seq[FunctionDeclNodePass.ParameterInfo] = {
    func match {
      case cppFunc: ICPPASTFunctionDefinition if !modifierFor(cppFunc).exists(_.modifierType == ModifierTypes.STATIC) =>
        val maybeOwner = safeGetBinding(cppFunc.getDeclarator.getName) match {
          case Some(o: ICPPBinding) if o.getOwner.isInstanceOf[CPPClassType] =>
            Some(o.getOwner.asInstanceOf[CPPClassType].getQualifiedName.mkString("."))
          case Some(o: ICPPBinding) if o.getOwner.isInstanceOf[CPPEnumeration] =>
            Some(o.getOwner.asInstanceOf[CPPEnumeration].getQualifiedName.mkString("."))
          case Some(o: ICPPBinding) if o.getOwner.isInstanceOf[CPPStructuredBindingComposite] =>
            Some(o.getOwner.asInstanceOf[CPPStructuredBindingComposite].getQualifiedName.mkString("."))
          case _ if cppFunc.getDeclarator.getName.isInstanceOf[CPPASTQualifiedName] =>
            Some(cppFunc.getDeclarator.getName.asInstanceOf[CPPASTQualifiedName].getQualifier.mkString("."))
          case _ if cppFunc.getParent.isInstanceOf[ICPPASTCompositeTypeSpecifier] =>
            Some(fullName(cppFunc.getParent))
          case _ => None
        }
        maybeOwner.toSeq.map { owner =>
          val tpe = s"${cleanType(owner)}*"
          new FunctionDeclNodePass.ParameterInfo(
            Defines.This,
            Defines.This,
            0,
            false,
            EvaluationStrategies.BY_SHARING,
            line(cppFunc),
            column(cppFunc),
            registerType(tpe)
          )
        }
      case _ => Seq.empty
    }
  }

  private def paramIsPackExpansion(parameter: IASTNode): Boolean = {
    parameter match {
      case p: CPPASTParameterDeclaration => p.getDeclarator.declaresParameterPack()
      case _                             => false
    }
  }

  protected def paramIsVariadic(parameter: IASTNode): Boolean = {
    parameter match {
      case p: CPPASTParameterDeclaration =>
        val paramName       = shortName(p.getDeclarator)
        val parentSignature = Try(parameter.getParent.getRawSignature.replace(" ", "")).toOption
        parentSignature.exists(_.contains(s"$paramName,...")) || parentSignature.exists(_.contains(s"$paramName..."))
      case _ => false
    }
  }

  private def parameterNodeInfo(parameter: IASTNode, paramIndex: Int): FunctionDeclNodePass.ParameterInfo = {
    val (name, codeString, tpe, variadic) = parameter match {
      case p: CASTParameterDeclaration =>
        (shortName(p.getDeclarator), code(p), typeForDeclSpecifier(p.getDeclSpecifier), false)
      case p: CPPASTParameterDeclaration =>
        val paramName  = shortName(p.getDeclarator)
        val tpe        = typeForDeclSpecifier(p.getDeclSpecifier)
        val isVariadic = paramIsVariadic(p) || paramIsPackExpansion(p)
        (paramName, code(p), tpe, isVariadic)
      case s: IASTSimpleDeclaration =>
        (
          s.getDeclarators.headOption
            .map(n => ASTStringUtil.getSimpleName(n.getName))
            .getOrElse(scopeLocalUniqueName("param")),
          code(s),
          typeForDeclSpecifier(s),
          false
        )
      case other =>
        (code(other), code(other), typeForDeclSpecifier(other), false)
    }
    new FunctionDeclNodePass.ParameterInfo(
      name,
      codeString,
      paramIndex,
      variadic,
      EvaluationStrategies.BY_VALUE,
      lineNumber = line(parameter),
      columnNumber = column(parameter),
      typeFullName = registerType(tpe)
    )
  }

  private def parameterNode(parameter: IASTNode, paramIndex: Int): NewMethodParameterIn = {
    val parameterInfo = parameterNodeInfo(parameter, paramIndex)
    val parameterNode =
      parameterInNode(
        parameter,
        parameterInfo.name,
        parameterInfo.code,
        parameterInfo.index,
        parameterInfo.isVariadic,
        parameterInfo.evaluationStrategy,
        parameterInfo.typeFullName
      )
    scope.addVariable(
      parameterInfo.name,
      parameterNode,
      parameterInfo.typeFullName,
      VariableScopeManager.ScopeType.MethodScope
    )
    parameterNode
  }

  private def astForMethodBody(
    body: Option[IASTStatement],
    blockNode: NewBlock,
    chainInits: Seq[ICPPASTConstructorChainInitializer],
    leadingAsts: Seq[Ast] = Seq.empty
  ): Ast = body match {
    case Some(b: IASTCompoundStatement) =>
      methodAstParentStack.push(blockNode)
      val chainInitAsts = chainInits.map(astForICPPASTConstructorChainInitializer)
      // Member initialization runs before the body. `leadingAsts` stays in front of it: it carries the
      // init-captures of a lambda, which are evaluated before anything else in the closure.
      val ast = astForBlockStatement(b, blockNode, leadingChildrenAsts = leadingAsts ++ chainInitAsts)
      methodAstParentStack.pop()
      ast
    case Some(b) =>
      scope.pushNewBlockScope(blockNode)
      methodAstParentStack.push(blockNode)
      val chainInitAsts = chainInits.map(astForICPPASTConstructorChainInitializer)
      val childAst      = astForNode(b)
      methodAstParentStack.pop()
      scope.popScope()
      blockAst(blockNode).withChildren(leadingAsts).withChildren(chainInitAsts).withChild(childAst)
    case None =>
      blockAst(blockNode).withChildren(leadingAsts)
  }

  private def setEvaluationStrategyForCaptures(lambdaExpression: ICPPASTLambdaExpression, bodyAst: Ast): Unit = {
    val captureDefault  = lambdaExpression.getCaptureDefault
    val strategyMapping = captureDefault match {
      case CaptureDefault.BY_REFERENCE => EvaluationStrategies.BY_REFERENCE
      case _                           => EvaluationStrategies.BY_VALUE
    }
    lambdaExpression.getCaptures match {
      case captures if captures.isEmpty && captureDefault == CaptureDefault.UNSPECIFIED => // do nothing
      case captures if captures.isEmpty                                                 =>
        bodyAst.nodes.foreach {
          case i: NewIdentifier if !scope.variableIsInMethodScope(i.name) =>
            scope.updateVariableReference(i, strategyMapping)
          case _ => // do nothing
        }
      case other =>
        // A capture without an identifier is a capture of `this` (ICPPASTCapture.capturesThisPointer).
        // GNUCPPSourceParser.capture records `[this]` with isByReference set and `[*this]` without it;
        // that bit is the only thing in CDT's AST that tells the two apart, so it must not be dropped.
        val capturesByName = other.map {
          case capture if capture.capturesThisPointer() => Defines.This                -> capture
          case capture                                  => code(capture.getIdentifier) -> capture
        }.toMap
        bodyAst.nodes.foreach {
          case identifier: NewIdentifier if !scope.variableIsInMethodScope(identifier.name) =>
            val strategy = capturesByName.get(identifier.name) match {
              case Some(capture) if capture.isByReference         => EvaluationStrategies.BY_REFERENCE
              case Some(capture) if capture.capturesThisPointer() => EvaluationStrategies.BY_VALUE
              case _                                              => strategyMapping
            }
            scope.updateVariableReference(identifier, strategy)
          case _ => // do nothing
        }
    }
  }

  /** Lowers the C++14 init-captures of `lambdaExpression` (`[n = expr]`, `[&n = expr]`).
    *
    * An init-capture declares a new variable that exists only inside the closure, initialized from an expression
    * evaluated in the enclosing scope. It is modelled as a local of the lambda method plus an assignment from the
    * initializer, placed before the lambda body so that the assignment dominates every use of the new name. The
    * identifiers the initializer reads are not in the lambda's method scope, so the ordinary capturing machinery
    * captures them - by reference exactly when the init-capture itself is a reference.
    *
    * Must be called with the lambda's method scope pushed and before the body is created, so that uses of the new name
    * in the body resolve to the local created here.
    */
  private def astsForInitCaptures(
    lambdaExpression: ICPPASTLambdaExpression
  ): (Seq[Ast], Seq[(NewIdentifier, String)]) = {
    val results = lambdaExpression.getCaptures.toIndexedSeq.collect { case initCapture: ICPPASTInitCapture =>
      val declarator = initCapture.getDeclarator
      val name       = shortName(declarator)
      val tpe        = registerType(typeFor(declarator))
      val local      = localNode(declarator, name, code(initCapture), tpe)
      scope.addVariable(name, local, tpe, VariableScopeManager.ScopeType.MethodScope)
      val strategy =
        if (initCapture.isByReference) EvaluationStrategies.BY_REFERENCE else EvaluationStrategies.BY_VALUE
      val initAst    = Option(declarator.getInitializer).map(init => astForInitializer(declarator, init))
      val strategies = initAst.toSeq.flatMap(_.nodes).collect {
        case identifier: NewIdentifier if !scope.variableIsInMethodScope(identifier.name) => identifier -> strategy
      }
      (Ast(local) +: initAst.toSeq, strategies)
    }
    (results.flatMap(_._1), results.flatMap(_._2))
  }

  private def createAndPushLambdaMethod(lambdaExpression: ICPPASTLambdaExpression): (NewMethod, NewMethodRef) = {
    val MethodFullNameInfo(name, fullName, signature, returnType) = methodFullNameInfo(lambdaExpression)
    val filename                                                  = fileName(lambdaExpression)
    val codeString                                                = code(lambdaExpression)

    val methodRef        = methodRefNode(lambdaExpression, fullName, fullName, fullName)
    val lambdaMethodNode = methodNode(lambdaExpression, name, codeString, fullName, Some(signature), filename)

    val lambdaMethodBlockNode = blockNode(lambdaExpression)
    methodAstParentStack.push(lambdaMethodNode)
    scope.pushNewMethodScope(fullName, name, lambdaMethodBlockNode, Some(methodRef))

    val parameterNodes = withIndex(parameters(lambdaExpression.getDeclarator)) { (p, i) => parameterNode(p, i) }
    val variadicParams = variadicParamsForCPPFunctionFromParam(lambdaExpression.getDeclarator, parameterNodes).map {
      param =>
        parameterInNode(
          lambdaExpression.getDeclarator,
          param.name,
          param.code,
          param.index,
          param.isVariadic,
          param.evaluationStrategy,
          param.typeFullName
        )
    }

    val parameterAsts                            = (parameterNodes ++ variadicParams).map(Ast(_))
    val (initCaptureAsts, initCaptureStrategies) = astsForInitCaptures(lambdaExpression)
    val lambdaBodyAst                            =
      astForMethodBody(Option(lambdaExpression.getBody), lambdaMethodBlockNode, Seq.empty, initCaptureAsts)
    setEvaluationStrategyForCaptures(lambdaExpression, lambdaBodyAst)
    // Identifiers read by an init-capture initializer must use the init-capture's own evaluation strategy,
    // not the lambda's capture default that setEvaluationStrategyForCaptures applies to the whole body.
    initCaptureStrategies.foreach { case (identifier, strategy) =>
      scope.updateVariableReference(identifier, strategy)
    }

    scope.popScope()
    methodAstParentStack.pop()

    val isStatic        = !lambdaExpression.getCaptures.exists(c => c.capturesThisPointer())
    val returnNode      = methodReturnNode(lambdaExpression, registerType(returnType))
    val virtualModifier = Some(modifierNode(lambdaExpression, ModifierTypes.VIRTUAL))
    val staticModifier  = Option.when(isStatic)(modifierNode(lambdaExpression, ModifierTypes.STATIC))
    val privateModifier = Some(modifierNode(lambdaExpression, ModifierTypes.PRIVATE))
    val lambdaModifier  = Some(modifierNode(lambdaExpression, ModifierTypes.LAMBDA))
    // VIRTUAL marks a method reached through a BINDING, not a direct CALL; javasrc2cpg does the same.
    val modifiers = List(virtualModifier, staticModifier, privateModifier, lambdaModifier).flatten.map(Ast(_))

    val lambdaMethodAst = Ast(lambdaMethodNode)
      .withChildren(parameterAsts)
      .withChild(lambdaBodyAst)
      .withChild(Ast(returnNode))
      .withChildren(modifiers)

    val parentNode = methodAstParentStack.collectFirst { case t: NewTypeDecl => t }
    Ast.storeInDiffGraph(lambdaMethodAst, diffGraph)
    parentNode.foreach { typeDeclNode =>
      diffGraph.addEdge(typeDeclNode, lambdaMethodNode, EdgeTypes.AST)
    }
    (lambdaMethodNode, methodRef)
  }

  private def createAndPushLambdaTypeDecl(
    lambdaExpression: ICPPASTLambdaExpression,
    lambdaMethodNode: NewMethod
  ): Unit = {
    registerType(lambdaMethodNode.fullName)
    val (astParentType, astParentFullName) = methodDeclarationParentInfo()
    val lambdaTypeDeclNode                 = typeDeclNode(
      lambdaExpression,
      lambdaMethodNode.name,
      lambdaMethodNode.fullName,
      lambdaMethodNode.filename,
      lambdaMethodNode.fullName,
      astParentType,
      astParentFullName,
      Seq(registerType(Defines.Function))
    )

    val functionBinding = NewBinding()
      .name(Defines.OperatorCall)
      .methodFullName(lambdaMethodNode.fullName)
      .signature(lambdaMethodNode.signature)

    val functionBindAst = Ast(functionBinding)
      .withBindsEdge(lambdaTypeDeclNode, functionBinding)
      .withRefEdge(functionBinding, lambdaMethodNode)

    Ast.storeInDiffGraph(Ast(lambdaTypeDeclNode), diffGraph)
    Ast.storeInDiffGraph(functionBindAst, diffGraph)
  }

}
