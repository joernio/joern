package io.joern.kotlin2cpg.ast

import io.joern.kotlin2cpg.Constants
import io.joern.kotlin2cpg.psi.PsiUtils
import io.joern.kotlin2cpg.psi.PsiUtils.nonUnderscoreDestructuringEntries
import io.joern.kotlin2cpg.types.TypeConstants
import io.joern.x2cpg.Ast
import io.joern.x2cpg.AstNodeBuilder.bindingNode
import io.joern.x2cpg.datastructures.Stack.*
import io.joern.x2cpg.Defines
import io.joern.x2cpg.ValidationMode
import io.shiftleft.codepropertygraph.generated.{
  DispatchTypes,
  EdgeTypes,
  EvaluationStrategies,
  ModifierTypes,
  Operators
}
import io.shiftleft.codepropertygraph.generated.nodes.NewBlock
import io.shiftleft.codepropertygraph.generated.nodes.NewCall
import io.shiftleft.codepropertygraph.generated.nodes.NewMethod
import io.shiftleft.codepropertygraph.generated.nodes.NewTypeDecl
import io.shiftleft.semanticcpg.language.*
import org.jetbrains.kotlin.descriptors.Modality
import org.jetbrains.kotlin.psi.*

import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.Random
import org.jetbrains.kotlin.descriptors.ClassDescriptor
import org.jetbrains.kotlin.descriptors.FunctionDescriptor
import org.jetbrains.kotlin.descriptors.{CallableMemberDescriptor, SimpleFunctionDescriptor}
import org.jetbrains.kotlin.types.SimpleType
import scala.jdk.CollectionConverters.*
import org.jetbrains.kotlin.descriptors.TypeParameterDescriptor
import scala.jdk.CollectionConverters.*
import org.jetbrains.kotlin.types.KotlinType

trait AstForDeclarationsCreator(implicit withSchemaValidation: ValidationMode) {
  this: AstCreator =>

  import AstCreator.AnonymousObjectContext
  import AstCreator.BindingInfo

  def astForClassOrObject(
    ktClass: KtClassOrObject,
    ctx: Option[AnonymousObjectContext] = None,
    annotations: Seq[KtAnnotationEntry] = Seq()
  ): Ast = {
    val className = ctx match {
      case Some(_) => "anonymous_obj"
      case None    => ktClass.getName
    }

    val classDesc = bindingUtils.getClassDesc(ktClass)

    val classFullName =
      nameRenderer.descFullName(classDesc).getOrElse {
        val fqName = ktClass.getContainingKtFile.getPackageFqName.toString
        s"$fqName.$className"
      }
    registerType(classFullName)

    val baseTypeFullNames =
      ktClass.getSuperTypeListEntries.asScala
        .flatMap { superTypeEntry =>
          val typeRef   = superTypeEntry.getTypeReference
          val superType = bindingUtils
            .getTypeRefType(typeRef)
            .flatMap(nameRenderer.typeFullName)

          superType.orElse {
            fullNameByImportPath(typeRef, ktClass.getContainingKtFile)
          }
        }
        .to(mutable.ArrayBuffer)

    if (baseTypeFullNames.isEmpty) {
      baseTypeFullNames.append(TypeConstants.JavaLangObject)
    }

    baseTypeFullNames.foreach(registerType)
    val typeDecl = typeDeclNode(ktClass, className, classFullName, relativizedPath, baseTypeFullNames.toSeq, None)
    scope.pushNewScope(typeDecl)
    methodAstParentStack.push(typeDecl)

    val primaryCtor       = ktClass.getPrimaryConstructor
    val constructorParams = ktClass.getPrimaryConstructorParameters.asScala.toList

    val (fullName, signature) =
      if (primaryCtor != null) {
        val constructorDesc = bindingUtils.getConstructorDesc(primaryCtor)
        val descFullName    = nameRenderer
          .descFullName(constructorDesc)
          .getOrElse(s"$classFullName.${Defines.ConstructorMethodName}")
        val signature = nameRenderer
          .funcDescSignature(constructorDesc)
          .getOrElse(s"${Defines.UnresolvedSignature}(${primaryCtor.getValueParameters.size()})")
        val fullName = nameRenderer.combineFunctionFullName(descFullName, signature)
        (fullName, signature)
      } else {
        val descFullName = s"$classFullName.${Defines.ConstructorMethodName}"
        val signature    = s"${TypeConstants.Void}()"
        val fullName     = nameRenderer.combineFunctionFullName(descFullName, signature)
        (fullName, signature)
      }
    val primaryCtorMethodNode =
      methodNode(primaryCtor, Defines.ConstructorMethodName, fullName, signature, relativizedPath)
    val ctorThisParam =
      parameterInNode(
        primaryCtor,
        Constants.ThisName,
        Constants.ThisName,
        index = 0,
        isVariadic = false,
        typeFullName = Option(classFullName),
        dynamicTypeHintFullName = Seq(classFullName),
        evaluationStrategy = EvaluationStrategies.BY_SHARING
      )
    scope.addToScope(Constants.ThisName, ctorThisParam)

    val constructorParamsAsts = Seq(Ast(ctorThisParam)) ++ withIndex(constructorParams) { (p, idx) =>
      astForParameter(p, idx)
    }

    val superCtorCallAsts = ktClass.getSuperTypeListEntries.asScala.toList.collect {
      case superTypeCallEntry: KtSuperTypeCallEntry =>
        val (superCtorFullName, superCtorSignature) =
          calleeFullnameAndSignature(
            superTypeCallEntry.getCalleeExpression,
            Defines.UnresolvedNamespace,
            s"${Defines.UnresolvedSignature}(${superTypeCallEntry.getValueArguments.size()})"
          )
        val superCtorCallNode = callNode(
          superTypeCallEntry,
          code(superTypeCallEntry),
          Defines.ConstructorMethodName,
          superCtorFullName,
          DispatchTypes.STATIC_DISPATCH,
          Some(superCtorSignature),
          Some(TypeConstants.Void)
        )
        val thisIdentifier =
          identifierNode(superTypeCallEntry, Constants.ThisName, Constants.ThisName, classFullName, Seq(classFullName))
        val thisAst = astWithRefEdgeMaybe(Constants.ThisName, thisIdentifier)
        callAst(superCtorCallNode, astsForKtCallExpressionArguments(superTypeCallEntry), Some(thisAst))
    }

    val memberSetCalls = constructorParams.collect {
      case ctorParam if ctorParam.hasValOrVar =>
        memberSetCallAst(ctorParam, classFullName)
    }

    val classDeclarations = Option(ktClass.getBody)
      .map(_.getDeclarations.asScala.filterNot(_.isInstanceOf[KtNamedFunction]))
      .getOrElse(List())

    val memberInitializerSetCalls =
      classDeclarations.collectAll[KtProperty].filter(_.getInitializer != null).map { decl =>
        val initializerAsts = astsForExpression(decl.getInitializer)
        val rhsAst          =
          if (initializerAsts.size == 1) initializerAsts.head
          else Ast(unknownNode(decl, "<empty>"))

        val thisIdentifier =
          identifierNode(decl, Constants.ThisName, Constants.ThisName, classFullName, Seq(classFullName))
        val thisAst = astWithRefEdgeMaybe(Constants.ThisName, thisIdentifier)

        val fieldIdentifier = fieldIdentifierNode(decl, decl.getName, decl.getName)
        val fieldAccessCall =
          operatorCallNode(decl, s"${Constants.ThisName}.${fieldIdentifier.canonicalName}", Operators.fieldAccess, None)
        val fieldAccessCallAst = callAst(fieldAccessCall, List(thisAst, Ast(fieldIdentifier)))

        val assignmentNode = operatorCallNode(
          decl,
          shortenCode(s"${fieldAccessCall.code} = ${decl.getInitializer.getText}"),
          Operators.assignment,
          None
        )
        callAst(assignmentNode, List(fieldAccessCallAst, rhsAst))
      }

    val anonymousInitExpressions = ktClass.getAnonymousInitializers.asScala
    val anonymousInitAsts        = anonymousInitExpressions.flatMap(astsForExpression(_))

    val constructorMethodReturn = methodReturnNode(ktClass.getPrimaryConstructor, TypeConstants.Void)
    val constructorAst          = methodAst(
      primaryCtorMethodNode,
      constructorParamsAsts,
      blockAst(
        blockNode(ktClass, "", TypeConstants.Void),
        superCtorCallAsts ++ memberSetCalls ++ memberInitializerSetCalls ++ anonymousInitAsts
      ),
      constructorMethodReturn,
      Seq(modifierNode(primaryCtor, ModifierTypes.CONSTRUCTOR))
    )
    val node =
      bindingNode(primaryCtorMethodNode.name, primaryCtorMethodNode.signature, primaryCtorMethodNode.fullName)
    val ctorBindingInfo =
      BindingInfo(node, List((typeDecl, node, EdgeTypes.BINDS), (node, primaryCtorMethodNode, EdgeTypes.REF)))

    val membersFromPrimaryCtorAsts = ktClass.getPrimaryConstructorParameters.asScala.toList.collect {
      case param if param.hasValOrVar =>
        val typeFullName = registerType(
          nameRenderer.typeFullName(bindingUtils.getVariableDesc(param).get.getType).getOrElse(TypeConstants.Any)
        )
        val memberNode_ = memberNode(param, param.getName, param.getName, typeFullName)
        scope.addToScope(param.getName, memberNode_)
        Ast(memberNode_)
    }

    val primaryCtorCall =
      callNode(
        ktClass.getPrimaryConstructor,
        Defines.ConstructorMethodName,
        primaryCtorMethodNode.name,
        primaryCtorMethodNode.fullName,
        DispatchTypes.STATIC_DISPATCH,
        Some(primaryCtorMethodNode.signature),
        Some(constructorMethodReturn.typeFullName)
      )

    val secondaryConstructorAsts =
      secondaryCtorAsts(ktClass.getSecondaryConstructors.asScala.toSeq, classFullName, primaryCtorCall)
    val _componentNMethodAsts = ktClass match {
      case typedExpr: KtClass if typedExpr.isData =>
        componentNMethodAsts(
          ktClass.getPrimaryConstructor,
          typeDecl,
          ktClass.getPrimaryConstructor.getValueParameters.asScala.toSeq
        )
      case _ => Seq()
    }
    val componentNBindingsInfo = _componentNMethodAsts.flatMap(_.root.collectAll[NewMethod]).map { methodNode =>
      val node = bindingNode(methodNode.name, methodNode.signature, methodNode.fullName)
      BindingInfo(node, List((typeDecl, node, EdgeTypes.BINDS), (node, methodNode, EdgeTypes.REF)))
    }

    val memberAsts        = classDeclarations.toSeq.map(astForMember)
    val innerTypeDeclAsts =
      classDeclarations.toSeq
        .collectAll[KtClassOrObject]
        .filterNot(desc => bindingUtils.getClassDesc(desc).isCompanionObject)
        .flatMap(astsForDeclaration(_))

    val classFunctions = Option(ktClass.getBody)
      .map(_.getFunctions.asScala.collect { case f: KtNamedFunction => f })
      .getOrElse(List())
    val methodAsts = classFunctions.toSeq.map { classFn =>
      astForMethod(classFn, withVirtualModifier = true)
    }
    val accessorMethodAsts =
      classDeclarations.toSeq.collect { case property: KtProperty => property }.flatMap { property =>
        property.getAccessors.asScala.toSeq
          .flatMap(accessor => astForPropertyAccessor(accessor, Some(classFullName), withVirtualModifier = true))
      }
    val methodAndAccessorAsts = methodAsts ++ accessorMethodAsts
    val bindingsInfo          = methodAndAccessorAsts.flatMap(_.root.collectAll[NewMethod]).map { _methodNode =>
      val node = bindingNode(_methodNode.name, _methodNode.signature, _methodNode.fullName)
      BindingInfo(node, List((typeDecl, node, EdgeTypes.BINDS), (node, _methodNode, EdgeTypes.REF)))
    }

    val annotationAsts = ktClass.getAnnotationEntries.asScala.map(astForAnnotationEntry).toSeq

    val modifiers = if (classDesc.getModality == Modality.ABSTRACT) {
      List(Ast(modifierNode(ktClass, ModifierTypes.ABSTRACT)))
    } else {
      Nil
    }

    val companionObjectAsts = ktClass.getCompanionObjects.asScala.map(astForClassOrObject(_, None))
    val children            =
      methodAndAccessorAsts ++ List(constructorAst) ++ membersFromPrimaryCtorAsts ++ secondaryConstructorAsts ++
        _componentNMethodAsts.toList ++ memberAsts ++ annotationAsts ++ modifiers ++ innerTypeDeclAsts ++ companionObjectAsts
    val ast = Ast(typeDecl).withChildren(children)

    (List(ctorBindingInfo) ++ bindingsInfo ++ componentNBindingsInfo).foreach(bindingInfoQueue.prepend)

    val genericBindingsInfo = createGenericMethodBindings(classDesc, classFunctions.toSeq, methodAsts, typeDecl)
    genericBindingsInfo.foreach(bindingInfoQueue.prepend)

    val finalAst = if (classDesc.isCompanionObject) {
      val companionMemberTypeFullName = ktClass.getParent.getParent match {
        case c: KtClassOrObject =>
          nameRenderer.descFullName(bindingUtils.getClassDesc(c)).getOrElse(TypeConstants.Any)
        case _ => TypeConstants.Any
      }
      registerType(companionMemberTypeFullName)

      val companionObjectMember = memberNode(
        ktClass,
        Constants.CompanionObjectMemberName,
        Constants.CompanionObjectMemberName,
        companionMemberTypeFullName
      )
      ast.withChild(Ast(companionObjectMember))
    } else {
      ast
    }
    methodAstParentStack.pop()
    scope.popScope()

    finalAst.withChildren(annotations.map(astForAnnotationEntry))
  }

  /** Creates additional method bindings for erased generic signatures. When a class implements a generic interface or
    * extends a generic class, we need to create bindings for both the concrete signature and the erased signature
    */
  private def createGenericMethodBindings(
    classDesc: ClassDescriptor,
    classFunctions: Seq[KtNamedFunction],
    methodAsts: Seq[Ast],
    typeDecl: NewTypeDecl
  ): Seq[BindingInfo] = {

    val genericSuperTypes = classDesc.getTypeConstructor.getSupertypes.asScala.collect {
      case simpleType: SimpleType if simpleType.getArguments.size() > 0 => simpleType
    }

    if (genericSuperTypes.isEmpty) {
      return Seq.empty
    }

    classFunctions.zip(methodAsts).flatMap { case (ktFunction, methodAst) =>
      methodAst.root.collectAll[NewMethod].flatMap { methodNode =>
        Option(bindingUtils.getFunctionDesc(ktFunction)).toSeq
          .flatMap(_.getOverriddenDescriptors.asScala)
          .flatMap { overriddenDesc =>
            createErasedSignature(overriddenDesc.getOriginal)
              .filter(_ != methodNode.signature)
              .map { signature =>
                val bindingNode_ = bindingNode(methodNode.name, signature, methodNode.fullName)
                BindingInfo(
                  bindingNode_,
                  List((typeDecl, bindingNode_, EdgeTypes.BINDS), (bindingNode_, methodNode, EdgeTypes.REF))
                )
              }
          }
      }
    }
  }

  /** Erases a Kotlin type by replacing type parameters with their upper bounds.
    */
  private def eraseType(kotlinType: KotlinType): Option[String] = {
    kotlinType.getConstructor.getDeclarationDescriptor match {
      case typeParam: TypeParameterDescriptor =>
        val upperBounds = typeParam.getUpperBounds.asScala
        if (upperBounds.isEmpty) {
          Some(TypeConstants.JavaLangObject)
        } else {
          nameRenderer.typeFullName(upperBounds.head)
        }
      case _ =>
        nameRenderer.typeFullName(kotlinType)
    }
  }

  /** Creates an erased signature for a function descriptor, replacing type parameters with their upper bounds.
    */
  def createErasedSignature(functionDesc: FunctionDescriptor): Option[String] = {
    val extRecvType = Option(functionDesc.getExtensionReceiverParameter) match {
      case None        => Some(None)
      case Some(param) => eraseType(param.getType).map(Some(_))
    }

    val paramTypes = functionDesc.getValueParameters.asScala
      .map(param => eraseType(param.getType))
      .toSeq

    val returnType = Option(functionDesc.getReturnType)
      .map(eraseType)
      .getOrElse(Some("void"))

    for {
      extTypeOpt     <- extRecvType
      returnTypeName <- returnType
      if paramTypes.forall(_.isDefined)
    } yield {
      val allParamTypes = (extTypeOpt.toSeq ++ paramTypes.flatten).mkString(",")
      s"$returnTypeName($allParamTypes)"
    }
  }

  private def memberSetCallAst(param: KtParameter, classFullName: String): Ast = {
    val typeFullName = registerType(
      bindingUtils
        .getVariableDesc(param)
        .flatMap(desc => nameRenderer.typeFullName(desc.getType))
        .getOrElse(TypeConstants.Any)
    )
    val paramName          = param.getName
    val paramIdentifier    = identifierNode(param, paramName, paramName, typeFullName)
    val paramIdentifierAst = astWithRefEdgeMaybe(paramName, paramIdentifier)
    val thisIdentifier     =
      identifierNode(param, Constants.ThisName, Constants.ThisName, classFullName, Seq(classFullName))
    val thisAst = astWithRefEdgeMaybe(Constants.ThisName, thisIdentifier)

    val fieldIdentifier = fieldIdentifierNode(param, paramName, paramName)
    val fieldAccessCall =
      operatorCallNode(param, s"${Constants.ThisName}.$paramName", Operators.fieldAccess, Option(typeFullName))
    val fieldAccessCallAst = callAst(fieldAccessCall, List(thisAst, Ast(fieldIdentifier)))

    val assignmentNode =
      operatorCallNode(param, s"${fieldAccessCall.code} = ${paramIdentifier.code}", Operators.assignment, None)
    callAst(assignmentNode, List(fieldAccessCallAst, paramIdentifierAst))
  }

  private def astsForDestructuringDeclarationWithRHS(expr: KtDestructuringDeclaration): Seq[Ast] = {
    val typedInit = Option(expr.getInitializer).collect {
      case c: KtCallExpression           => c
      case dqe: KtDotQualifiedExpression => dqe
      case ac: KtArrayAccessExpression   => ac
      case pf: KtPostfixExpression       => pf
      case w: KtWhenExpression           => w
      case i: KtIfExpression             => i
    }
    if (typedInit.isEmpty) {
      logger.warn(
        s"Unhandled case for destructuring declaration: `${expr.getText}`; type: `${expr.getInitializer.getClass}` in this file `$relativizedPath`."
      )
      return Seq()
    }
    val rhsCall             = typedInit.get
    val callRhsTypeFullName = registerType(exprTypeFullName(rhsCall).getOrElse(TypeConstants.Any))

    val localsForEntries = localsForDestructuringEntries(expr)

    val isCtor = expr.getInitializer match {
      case _: KtCallExpression => typeInfoProvider.isConstructorCall(rhsCall).getOrElse(false)
      case _                   => false
    }
    val tmpName         = s"${Constants.TmpLocalPrefix}${tmpKeyPool.next}"
    val localForTmpNode = localNode(expr, tmpName, shortenCode(tmpName), callRhsTypeFullName)
    scope.addToScope(localForTmpNode.name, localForTmpNode)
    val localForTmpAst = Ast(localForTmpNode)

    val assignmentLhsNode = identifierNode(expr, tmpName, shortenCode(tmpName), localForTmpNode.typeFullName)
    val assignmentLhsAst  = Ast(assignmentLhsNode).withRefEdge(assignmentLhsNode, localForTmpNode)
    val tmpAssignmentAst  =
      if (isCtor) {
        val assignmentRhsNode =
          operatorCallNode(expr, Constants.Alloc, Operators.alloc, Option(localForTmpNode.typeFullName))
        val assignmentNode =
          operatorCallNode(expr, shortenCode(s"$tmpName  = ${Constants.Alloc}"), Operators.assignment, None)
        callAst(assignmentNode, List(assignmentLhsAst, Ast(assignmentRhsNode)))
      } else {
        expr.getInitializer match {
          case accessExpression: KtArrayAccessExpression =>
            astForArrayAccess(accessExpression)
          case expression: KtPostfixExpression =>
            astForPostfixExpression(expression)
          case expression: KtWhenExpression =>
            astForWhenAsExpression(expression)
          case expression: KtIfExpression =>
            astForIfAsExpression(expression)
          case _ =>
            val assignmentNode =
              operatorCallNode(
                expr.getInitializer,
                shortenCode(s"$tmpName = ${rhsCall.getText}"),
                Operators.assignment,
                None
              )
            val assignmentRhsAst =
              astsForExpression(rhsCall).headOption.getOrElse(Ast(unknownNode(rhsCall, Constants.Empty)))
            callAst(assignmentNode, List(assignmentLhsAst, assignmentRhsAst))
        }
      }
    val tmpAssignmentPrologue = rhsCall match {
      case call: KtCallExpression if isCtor =>
        val initReceiverNode =
          identifierNode(expr, tmpName, tmpName, localForTmpNode.typeFullName).argumentIndex(0)
        val initReceiverAst       = Ast(initReceiverNode).withRefEdge(initReceiverNode, localForTmpNode)
        val argAsts               = astsForKtCallExpressionArguments(call)
        val (fullName, signature) =
          calleeFullnameAndSignature(
            call.getCalleeExpression,
            Defines.UnresolvedNamespace,
            s"${Defines.UnresolvedSignature}(${call.getValueArguments.size()})"
          )
        registerType(exprTypeFullName(expr).getOrElse(TypeConstants.Any))
        val initCallNode = callNode(
          expr,
          Defines.ConstructorMethodName,
          Defines.ConstructorMethodName,
          fullName,
          DispatchTypes.STATIC_DISPATCH,
          Some(signature),
          Some(TypeConstants.Void)
        )
        Seq(callAst(initCallNode, argAsts, Some(initReceiverAst), None))
      case _ => Seq()
    }

    val assignmentsForEntries = nonUnderscoreDestructuringEntries(expr).zipWithIndex.map { case (entry, idx) =>
      val rhsBaseAst =
        astWithRefEdgeMaybe(
          localForTmpNode.name,
          identifierNode(entry, localForTmpNode.name, shortenCode(localForTmpNode.name), localForTmpNode.typeFullName)
            .argumentIndex(0)
        )
      assignmentAstForDestructuringEntry(entry, rhsBaseAst, idx + 1)
    }
    localsForEntries ++ Seq(localForTmpAst) ++
      Seq(tmpAssignmentAst) ++ tmpAssignmentPrologue ++ assignmentsForEntries

  }

  /*
   _______ example lowering _________
  | val (one, two) = person
  |
  | -> LOCAL one
  | -> LOCAL two
  | -> CALL one = person.component1()
  | -> CALL two = person.component2()
  |__________________________________
   */
  private def astsForDestructuringDeclarationWithVarRHS(expr: KtDestructuringDeclaration): Seq[Ast] = {
    val typedInit = Option(expr.getInitializer).collect { case e: KtNameReferenceExpression => e }
    if (typedInit.isEmpty) {
      logger.warn(s"Unhandled case for destructuring declaration: `${expr.getText}` in this file '$relativizedPath'.")
      return Seq()
    }

    val assignmentsForEntries =
      nonUnderscoreDestructuringEntries(expr).zipWithIndex.map { case (entry, idx) =>
        val rhsBaseAst = astForNameReference(typedInit.get)
        assignmentAstForDestructuringEntry(entry, rhsBaseAst, idx + 1)
      }
    val localsForEntries = localsForDestructuringEntries(expr)
    localsForEntries ++ assignmentsForEntries
  }

  def localsForDestructuringEntries(destructuring: KtDestructuringDeclaration): Seq[Ast] = {
    destructuring.getEntries.asScala
      .filterNot(_.getText == Constants.UnusedDestructuringEntryText)
      .map { entry =>
        val entryTypeFullName = registerType(
          bindingUtils
            .getVariableDesc(entry)
            .flatMap(desc => nameRenderer.typeFullName(desc.getType))
            .getOrElse(TypeConstants.Any)
        )
        val entryName = code(entry)
        val node      = localNode(entry, entryName, shortenCode(entryName), entryTypeFullName)
        scope.addToScope(entryName, node)
        Ast(node)
      }
      .toSeq
  }

  def astsForDestructuringDeclaration(expr: KtDestructuringDeclaration): Seq[Ast] = {
    val hasNonRefExprRHS = expr.getInitializer match {
      case _: KtNameReferenceExpression => false
      case _: KtExpression              => true
      case null                         => false
    }
    if (hasNonRefExprRHS) astsForDestructuringDeclarationWithRHS(expr)
    else astsForDestructuringDeclarationWithVarRHS(expr)
  }

  private def componentNMethodAsts(
    originNode: KtPrimaryConstructor,
    typeDecl: NewTypeDecl,
    parameters: Seq[KtParameter]
  ): Seq[Ast] = {
    parameters.zipWithIndex.map { case (valueParam, idx) =>
      val typeFullName = registerType(
        bindingUtils
          .getVariableDesc(valueParam)
          .flatMap(desc => nameRenderer.typeFullName(desc.getType))
          .getOrElse(TypeConstants.Any)
      )

      val thisParam =
        parameterInNode(
          originNode,
          Constants.ThisName,
          Constants.ThisName,
          index = 0,
          isVariadic = false,
          typeFullName = Option(typeDecl.fullName),
          dynamicTypeHintFullName = Seq(),
          evaluationStrategy = EvaluationStrategies.BY_SHARING
        )
      val thisIdentifier =
        identifierNode(valueParam, Constants.ThisName, Constants.ThisName, typeDecl.fullName, Seq(typeDecl.fullName))
      val thisAst = Ast(thisIdentifier).withRefEdge(thisIdentifier, thisParam)

      val fieldIdentifier = fieldIdentifierNode(valueParam, valueParam.getName, shortenCode(valueParam.getName))
      val fieldAccessCall = operatorCallNode(
        valueParam,
        s"${Constants.ThisName}.${valueParam.getName}",
        Operators.fieldAccess,
        Option(typeFullName)
      )
      val fieldAccessCallAst = callAst(fieldAccessCall, List(thisAst, Ast(fieldIdentifier)))
      val methodBlockAst     = blockAst(
        blockNode(valueParam, fieldAccessCall.code, typeFullName),
        List(returnAst(returnNode(valueParam, Constants.RetCode), List(fieldAccessCallAst)))
      )

      val componentIdx  = idx + 1
      val componentName = s"${Constants.ComponentNPrefix}$componentIdx"
      val signature     = s"$typeFullName()"
      val fullName      = s"${typeDecl.fullName}.$componentName:$signature"
      methodAst(
        methodNode(valueParam, componentName, fullName, signature, relativizedPath),
        Seq(Ast(thisParam)),
        methodBlockAst,
        methodReturnNode(valueParam, typeFullName)
      )
    }
  }

  private def secondaryCtorAsts(
    ctors: Seq[KtSecondaryConstructor],
    classFullName: String,
    primaryCtorCall: NewCall
  ): Seq[Ast] = {
    ctors.map { ctor =>
      val primaryCtorCallAst = List(Ast(primaryCtorCall.copy))
      val constructorParams  = ctor.getValueParameters.asScala.toList

      val constructorDesc = bindingUtils.getConstructorDesc(ctor)
      val descFullName    = nameRenderer
        .descFullName(constructorDesc)
        .getOrElse(s"$classFullName.${Defines.ConstructorMethodName}")
      val signature = nameRenderer
        .funcDescSignature(constructorDesc)
        .getOrElse(s"${Defines.UnresolvedSignature}(${ctor.getValueParameters.size()})")
      val fullName                = nameRenderer.combineFunctionFullName(descFullName, signature)
      val secondaryCtorMethodNode =
        methodNode(ctor, Defines.ConstructorMethodName, fullName, signature, relativizedPath)
      scope.pushNewScope(secondaryCtorMethodNode)

      val ctorThisParam =
        parameterInNode(
          ctor,
          Constants.ThisName,
          Constants.ThisName,
          index = 0,
          isVariadic = false,
          typeFullName = Option(classFullName),
          dynamicTypeHintFullName = Seq(classFullName),
          evaluationStrategy = EvaluationStrategies.BY_SHARING
        )
      scope.addToScope(Constants.ThisName, ctorThisParam)

      val constructorParamsAsts = Seq(Ast(ctorThisParam)) ++
        withIndex(constructorParams) { (p, idx) => astForParameter(p, idx) }

      val ctorMethodBlockAst =
        ctor.getBodyExpression match {
          case b: KtBlockExpression =>
            astForBlock(b, preStatements = Option(primaryCtorCallAst))
          case null =>
            val node = NewBlock().code(Constants.Empty).typeFullName(TypeConstants.Any)
            blockAst(node, primaryCtorCallAst)
        }
      scope.popScope()

      val ctorMethodReturnNode = methodReturnNode(ctor, TypeConstants.Void)

      // TODO: see if necessary to take the other asts for the ctorMethodBlock
      methodAst(
        secondaryCtorMethodNode,
        constructorParamsAsts,
        ctorMethodBlockAst,
        ctorMethodReturnNode,
        Seq(modifierNode(ctor, ModifierTypes.CONSTRUCTOR))
      )
    }
  }

  protected def astForObjectLiteralExpr(
    expr: KtObjectLiteralExpression,
    annotations: Seq[KtAnnotationEntry] = Seq()
  ): Ast = {
    val parentFn = KtPsiUtil.getTopmostParentOfTypes(expr, classOf[KtNamedFunction])
    val ctx      =
      Option(parentFn)
        .collect { case namedFn: KtNamedFunction => namedFn }
        .map(AnonymousObjectContext(_))
        .getOrElse(AnonymousObjectContext(expr.getContainingKtFile))

    val idxOpt  = PsiUtils.objectIdxMaybe(expr.getObjectDeclaration, parentFn)
    val idx     = idxOpt.getOrElse(Random.nextInt())
    val tmpName = s"tmp_obj_$idx"

    val typeDeclAst      = astForClassOrObject(expr.getObjectDeclaration, Some(ctx))
    val typeDeclFullName = typeDeclAst.root.get.asInstanceOf[NewTypeDecl].fullName

    val localForTmp = localNode(expr, tmpName, shortenCode(tmpName), typeDeclFullName)
    scope.addToScope(tmpName, localForTmp)
    val localAst = Ast(localForTmp)

    val rhsAst = Ast(operatorCallNode(expr, Operators.alloc, Operators.alloc, None))

    val identifier    = identifierNode(expr, tmpName, shortenCode(tmpName), localForTmp.typeFullName)
    val identifierAst = astWithRefEdgeMaybe(identifier.name, identifier)

    val assignmentNode =
      operatorCallNode(expr, shortenCode(s"${identifier.name} = <alloc>"), Operators.assignment, None)
    val assignmentCallAst = callAst(assignmentNode, List(identifierAst) ++ List(rhsAst))
    val initSignature     = s"${TypeConstants.Void}()"
    val initFullName      = s"$typeDeclFullName.${Defines.ConstructorMethodName}:$initSignature"
    val initCallNode      =
      callNode(
        expr,
        Defines.ConstructorMethodName,
        Defines.ConstructorMethodName,
        initFullName,
        DispatchTypes.STATIC_DISPATCH,
        Some(initSignature),
        Some(TypeConstants.Void)
      )

    val initReceiverNode = identifierNode(expr, identifier.name, shortenCode(identifier.name), identifier.typeFullName)
    val initReceiverAst  =
      Ast(initReceiverNode).withRefEdge(initReceiverNode, localForTmp)
    val initAst = callAst(initCallNode, Seq(), Option(initReceiverAst))

    val refTmpNode = identifierNode(expr, tmpName, shortenCode(tmpName), localForTmp.typeFullName)
    val refTmpAst  = astWithRefEdgeMaybe(refTmpNode.name, refTmpNode)

    blockAst(
      blockNode(expr, code(expr), TypeConstants.Any),
      Seq(typeDeclAst, localAst, assignmentCallAst, initAst, refTmpAst).toList
    )
      .withChildren(annotations.map(astForAnnotationEntry))
  }

  def astsForProperty(expr: KtProperty, annotations: Seq[KtAnnotationEntry] = Seq()): Seq[Ast] = {
    val explicitTypeName   = Option(expr.getTypeReference).map(_.getText).getOrElse(TypeConstants.Any)
    val elem               = expr.getIdentifyingElement
    val accessorMethodAsts = expr.getAccessors.asScala.toSeq.flatMap(accessor => astForPropertyAccessor(accessor))

    val hasRHSCtorCall =
      Option(expr.getDelegateExpressionOrInitializer).flatMap(typeInfoProvider.isConstructorCall).getOrElse(false)
    val ctorCallExprMaybe =
      if (hasRHSCtorCall) {
        expr.getDelegateExpressionOrInitializer match {
          case c: KtCallExpression      => Some(c)
          case q: KtQualifiedExpression =>
            q.getSelectorExpression match {
              case qc: KtCallExpression => Some(qc)
              case _                    => None
            }
          case _ => None
        }
      } else None
    val hasRHSObjectLiteral = expr.getDelegateExpressionOrInitializer match {
      case _: KtObjectLiteralExpression => true
      case _                            => false
    }
    if (ctorCallExprMaybe.nonEmpty) {
      val callExpr          = ctorCallExprMaybe.get
      val localTypeFullName =
        bindingUtils
          .getVariableDesc(expr)
          .flatMap(desc => nameRenderer.typeFullName(desc.getType))
          .orElse(fullNameByImportPath(expr.getTypeReference, expr.getContainingKtFile))
          .getOrElse(explicitTypeName)
      registerType(localTypeFullName)
      val local = localNode(expr, expr.getName, code(expr), localTypeFullName)
      scope.addToScope(expr.getName, local)
      val localAst = Ast(local)

      val typeFullName = registerType(
        exprTypeFullName(expr.getDelegateExpressionOrInitializer).getOrElse(Defines.UnresolvedNamespace)
      )
      val rhsAst = Ast(operatorCallNode(expr, Operators.alloc, Operators.alloc, Option(typeFullName)))

      val identifier    = identifierNode(elem, elem.getText, code(elem), local.typeFullName)
      val identifierAst = astWithRefEdgeMaybe(identifier.name, identifier)

      val assignmentNode =
        operatorCallNode(expr, code(expr), Operators.assignment, None)
      val assignmentCallAst = callAst(assignmentNode, List(identifierAst) ++ List(rhsAst))

      val (fullName, signature) =
        calleeFullnameAndSignature(
          callExpr.getCalleeExpression,
          Defines.UnresolvedNamespace,
          s"${Defines.UnresolvedSignature}(${callExpr.getValueArguments.size()})"
        )
      val initCallNode = callNode(
        callExpr,
        code(callExpr),
        Defines.ConstructorMethodName,
        fullName,
        DispatchTypes.STATIC_DISPATCH,
        Some(signature),
        Some(TypeConstants.Void)
      )
      val initReceiverNode =
        identifierNode(expr, identifier.name, shortenCode(identifier.name), identifier.typeFullName)
      val initReceiverAst = Ast(initReceiverNode).withRefEdge(initReceiverNode, local)
      val argAsts         = astsForKtCallExpressionArguments(callExpr)

      val initAst =
        callAst(initCallNode, argAsts, Option(initReceiverAst))
          .withChildren(annotations.map(astForAnnotationEntry))
      Seq(localAst, assignmentCallAst, initAst) ++ accessorMethodAsts
    } else if (hasRHSObjectLiteral) {
      val typedExpr = expr.getDelegateExpressionOrInitializer.asInstanceOf[KtObjectLiteralExpression]
      val parentFn  = KtPsiUtil.getTopmostParentOfTypes(expr, classOf[KtNamedFunction])
      val ctx       =
        Option(parentFn)
          .collect { case namedFn: KtNamedFunction => namedFn }
          .map(AnonymousObjectContext(_))
          .getOrElse(AnonymousObjectContext(expr.getContainingKtFile))

      val typeDeclAst      = astForClassOrObject(typedExpr.getObjectDeclaration, Some(ctx))
      val typeDeclFullName = typeDeclAst.root.get.asInstanceOf[NewTypeDecl].fullName

      val node = localNode(expr, expr.getName, shortenCode(expr.getName), typeDeclFullName)
      scope.addToScope(expr.getName, node)
      val localAst = Ast(node)

      val typeFullName = registerType(
        exprTypeFullName(expr.getDelegateExpressionOrInitializer).getOrElse(Defines.UnresolvedNamespace)
      )
      val rhsAst = Ast(operatorCallNode(expr, Operators.alloc, Operators.alloc, None))

      val identifier    = identifierNode(elem, elem.getText, code(elem), node.typeFullName)
      val identifierAst = astWithRefEdgeMaybe(identifier.name, identifier)

      val assignmentNode    = operatorCallNode(expr, code(expr), Operators.assignment, None)
      val assignmentCallAst = callAst(assignmentNode, List(identifierAst) ++ List(rhsAst))
      val initSignature     = s"${TypeConstants.Void}()"
      val initFullName      = s"$typeFullName${Defines.ConstructorMethodName}:$initSignature"
      val initCallNode      = callNode(
        expr,
        Defines.ConstructorMethodName,
        Defines.ConstructorMethodName,
        initFullName,
        DispatchTypes.STATIC_DISPATCH,
        Some(initSignature),
        Some(TypeConstants.Void)
      )
      val initReceiverNode = identifierNode(expr, identifier.name, identifier.name, identifier.typeFullName)
      val initReceiverAst  = Ast(initReceiverNode).withRefEdge(initReceiverNode, node)

      val initAst =
        callAst(initCallNode, Seq(), Option(initReceiverAst))
          .withChildren(annotations.map(astForAnnotationEntry))
      Seq(typeDeclAst, localAst, assignmentCallAst, initAst) ++ accessorMethodAsts
    } else {
      val typeFullName = bindingUtils
        .getVariableDesc(expr)
        .flatMap(desc => nameRenderer.typeFullName(desc.getType))
        .orElse(fullNameByImportPath(expr.getTypeReference, expr.getContainingKtFile))
        .getOrElse(explicitTypeName)
      registerType(typeFullName)
      val node = localNode(expr, expr.getName, shortenCode(expr.getName), typeFullName)
      scope.addToScope(expr.getName, node)
      val localAst = Ast(node)

      if (expr.getDelegateExpressionOrInitializer != null) {
        val rhsAsts        = astsForExpression(expr.getDelegateExpressionOrInitializer)
        val identifier     = identifierNode(elem, code(elem), code(elem), typeFullName)
        val identifierAst  = astWithRefEdgeMaybe(identifier.name, identifier)
        val assignmentNode = operatorCallNode(expr, code(expr), Operators.assignment, None)
        val call           =
          callAst(assignmentNode, identifierAst :: rhsAsts.lastOption.toList)
            .withChildren(annotations.map(astForAnnotationEntry))
        Seq(localAst) ++ rhsAsts.dropRight(1) ++ Seq(call) ++ accessorMethodAsts
      } else {
        Seq(localAst) ++ accessorMethodAsts
      }
    }
  }

  private def astForMember(decl: KtDeclaration): Ast = {
    val name             = Option(decl.getName).getOrElse(TypeConstants.Any)
    val explicitTypeName = decl.getOriginalElement match {
      case p: KtProperty if p.getTypeReference != null => p.getTypeReference.getText
      case _                                           => TypeConstants.Any
    }
    val typeFullName = decl match {
      case typed: KtProperty =>
        bindingUtils
          .getVariableDesc(typed)
          .flatMap(desc => nameRenderer.typeFullName(desc.getType))
          .orElse(fullNameByImportPath(typed.getTypeReference, typed.getContainingKtFile))
          .getOrElse(explicitTypeName)
      case _ => explicitTypeName
    }
    registerType(typeFullName)

    val annotationAsts = decl match {
      case property: KtProperty => property.getAnnotationEntries.asScala.toSeq.map(astForAnnotationEntry)
      case _                    => Seq.empty
    }

    val node = memberNode(decl, name, shortenCode(name), typeFullName)
    scope.addToScope(name, node)
    Ast(node).withChildren(annotationAsts)
  }

}
