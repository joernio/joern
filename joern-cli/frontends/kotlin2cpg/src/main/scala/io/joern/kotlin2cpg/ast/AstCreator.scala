package io.joern.kotlin2cpg.ast

import io.joern.kotlin2cpg.{Constants, KtFileWithMeta}
import io.joern.kotlin2cpg.datastructures.Scope
import io.joern.kotlin2cpg.types.{NameRenderer, TypeConstants, TypeInfoProvider}
import io.joern.x2cpg.{Ast, AstCreatorBase, Defines, ValidationMode}
import io.joern.x2cpg.datastructures.Stack.*
import io.joern.x2cpg.utils.{IntervalKeyPool, OffsetUtils}
import io.shiftleft.codepropertygraph.generated.*
import io.shiftleft.codepropertygraph.generated.nodes.*
import io.shiftleft.semanticcpg.language.*
import io.shiftleft.semanticcpg.language.types.structure.NamespaceTraversal
import org.jetbrains.kotlin.com.intellij.psi.PsiElement
import org.jetbrains.kotlin.descriptors.{
  DeclarationDescriptor,
  DescriptorVisibilities,
  DescriptorVisibility,
  FunctionDescriptor
}
import org.jetbrains.kotlin.lexer.{KtToken, KtTokens}
import org.jetbrains.kotlin.psi.*
import org.jetbrains.kotlin.resolve.BindingContext
import org.slf4j.{Logger, LoggerFactory}

import scala.annotation.tailrec
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.Try
import scala.util.control.NonFatal
import org.jetbrains.kotlin.types.KotlinType

object AstCreator {
  case class AnonymousObjectContext(declaration: KtElement)
  case class BindingInfo(node: NewBinding, edgeMeta: Seq[(NewNode, NewNode, String)])
  case class ClosureBindingDef(node: NewClosureBinding, captureEdgeTo: Option[NewMethodRef], refEdgeTo: NewNode)

  case class ReceiverInfo(
    ctorParamAst: Ast,
    receiverName: String,
    hasReceiver: Boolean,
    isStaticReference: Boolean,
    receiverTypeFullName: String
  )

  sealed trait SamImplInfo {
    def relativizedPath: String
    def samImplClass: String
    def methodRefName: String
    def signature: String
    def inheritsFrom: List[String]
    def samMethodName: String
    def samMethodSig: String
    def samGenericMethodSig: Option[String]
    def samMethodParams: List[(String, String)]
    def expr: KtCallableReferenceExpression
  }

  case class BoundSamInfo(
    relativizedPath: String,
    samImplClass: String,
    methodRefName: String,
    signature: String,
    inheritsFrom: List[String],
    samMethodName: String,
    samMethodSig: String,
    samMethodReturn: String,
    samGenericMethodSig: Option[String],
    receiverParam: Ast,
    receiverTypeFullName: String,
    samMethodParams: List[(String, String)],
    isStaticReference: Boolean,
    expr: KtCallableReferenceExpression
  ) extends SamImplInfo

  case class UnboundSamInfo(
    relativizedPath: String,
    samImplClass: String,
    methodRefName: String,
    signature: String,
    inheritsFrom: List[String],
    samMethodName: String,
    samMethodSig: String,
    samGenericMethodSig: Option[String],
    samMethodParams: List[(String, String)],
    expr: KtCallableReferenceExpression
  ) extends SamImplInfo

  def namespaceBlockFullName(relativizedPath: String, packageName: String): String =
    if (packageName == Constants.Root) NamespaceTraversal.globalNamespaceName
    else s"$relativizedPath:$packageName"

  def fakeGlobalTypeDeclFullName(relativizedPath: String, packageName: String): String =
    s"$relativizedPath:${namespaceBlockFullName(relativizedPath, packageName)}"

  def offsetSource(disableFileContent: Boolean): Option[OffsetUtils.OffsetSourceType] =
    Option.unless(disableFileContent)(OffsetUtils.OffsetSourceType.Utf_16)

  def psiOffsets(element: PsiElement): Option[(Int, Int)] =
    Option(element).map { someElement =>
      val textRange = someElement.getTextRange
      (textRange.getStartOffset, textRange.getEndOffset)
    }
}

class AstCreator(
  fileWithMeta: KtFileWithMeta,
  bindingContext: BindingContext,
  usedTypes: mutable.Set[String],
  samInfoEntriesByImplClass: mutable.Map[String, AstCreator.SamImplInfo],
  disableFileContent: Boolean
)(implicit withSchemaValidation: ValidationMode)
    extends AstCreatorBase[PsiElement, AstCreator](fileWithMeta.filename)
    with AstForDeclarationsCreator
    with AstForPrimitivesCreator
    with AstForFunctionsCreator
    with AstForStatementsCreator
    with AstForExpressionsCreator {

  import AstCreator.{BindingInfo, ClosureBindingDef, SamImplInfo}

  protected val closureBindingDefQueue: mutable.ArrayBuffer[ClosureBindingDef] = mutable.ArrayBuffer.empty
  protected val bindingInfoQueue: mutable.ArrayBuffer[BindingInfo]             = mutable.ArrayBuffer.empty
  protected val lambdaAstQueue: mutable.ArrayBuffer[Ast]                       = mutable.ArrayBuffer.empty
  protected val lambdaBindingInfoQueue: mutable.ArrayBuffer[BindingInfo]       = mutable.ArrayBuffer.empty
  protected val methodAstParentStack: Stack[NewNode]                           = new Stack()

  protected val tmpKeyPool             = new IntervalKeyPool(first = 1, last = Long.MaxValue)
  protected val destructedParamKeyPool = new IntervalKeyPool(first = 1, last = Long.MaxValue)
  protected val iteratorKeyPool        = new IntervalKeyPool(first = 1, last = Long.MaxValue)

  protected val relativizedPath: String = fileWithMeta.relativizedPath

  protected val scope: Scope[String, DeclarationNew, NewNode] = new Scope()
  protected val debugScope: mutable.Stack[KtDeclaration]      = mutable.Stack.empty[KtDeclaration]

  protected val nameRenderer     = new NameRenderer()
  protected val bindingUtils     = new BindingContextUtils(bindingContext)
  protected val typeInfoProvider = new TypeInfoProvider(bindingContext)

  def createAst(): DiffGraphBuilder = {
    logger.debug(s"Started parsing file '${fileWithMeta.filename}'.")
    val defaultTypes = Set(TypeConstants.JavaLangObject, TypeConstants.Kotlin)
    defaultTypes.foreach(registerType)
    storeInDiffGraph(astForFile(fileWithMeta))
    diffGraph
  }

  protected val logger: Logger = LoggerFactory.getLogger(classOf[AstCreator])

  /** Add `typeName` to a global map and return it. The map is later passed to a pass that creates TYPE nodes for each
    * key in the map.
    */
  protected def registerType(typeName: String): String = {
    usedTypes.add(typeName)
    typeName
  }

  protected def registerSamInfo(samInfo: SamImplInfo): Unit = {
    samInfoEntriesByImplClass.getOrElseUpdate(samInfo.samImplClass, samInfo)
  }

  protected def getFallback[T](
    expr: KtExpression,
    propertyExtractor: FunctionDescriptor => Option[T]
  ): Option[FunctionDescriptor] = {
    val candidates = bindingUtils.getAmbiguousCalledFunctionDescs(expr)
    if (candidates.isEmpty) {
      return None
    }

    val candidateProperties = candidates.map(propertyExtractor)
    val allPropertiesEqual  = candidateProperties.forall(_ == candidateProperties.head)

    if (allPropertiesEqual) {
      candidates.headOption
    } else {
      None
    }
  }

  protected def getAmbiguousFuncDescIfFullNamesEqual(expr: KtExpression): Option[FunctionDescriptor] = {
    getFallback(expr, nameRenderer.descFullName)
  }

  protected def getAmbiguousFuncDescIfSignaturesEqual(expr: KtExpression): Option[FunctionDescriptor] = {
    getFallback(expr, nameRenderer.funcDescSignature)
  }

  protected def calleeFullnameAndSignature(
    calleeExpr: KtExpression,
    fullNameFallback: => String,
    signatureFallback: => String
  ): (String, String) = {
    val funcDesc     = bindingUtils.getCalledFunctionDesc(calleeExpr)
    val descFullName = funcDesc
      .orElse(getAmbiguousFuncDescIfFullNamesEqual(calleeExpr))
      .flatMap(nameRenderer.descFullName)
      .getOrElse(fullNameFallback)
    val signature = funcDesc
      .orElse(getAmbiguousFuncDescIfSignaturesEqual(calleeExpr))
      .flatMap(nameRenderer.funcDescSignature)
      .getOrElse(signatureFallback)
    val fullName = nameRenderer.combineFunctionFullName(descFullName, signature)

    (fullName, signature)
  }

  protected def getCalleeExpr(expr: KtQualifiedExpression): KtExpression = {
    expr.getSelectorExpression match {
      case qualifiedExpression: KtQualifiedExpression =>
        getCalleeExpr(qualifiedExpression)
      case callExpr: KtCallExpression =>
        callExpr.getCalleeExpression
    }
  }

  // TODO: use this everywhere in kotlin2cpg instead of manual .getText calls
  override def code(element: PsiElement): String =
    shortenCode(element.getText)

  override def line(element: PsiElement): Option[Int] =
    Try(element.getContainingFile.getViewProvider.getDocument.getLineNumber(element.getTextOffset) + 1).toOption

  override def column(element: PsiElement): Option[Int] = {
    for {
      lineNumber <- line(element)
      lineOffset <- Try(
        element.getContainingFile.getViewProvider.getDocument.getLineStartOffset(lineNumber - 1)
      ).toOption
    } yield element.getTextOffset - lineOffset
  }

  override def lineEnd(element: PsiElement): Option[Int] = {
    val lastElement = element match {
      case namedFn: KtNamedFunction =>
        Option(namedFn.getBodyBlockExpression)
          .map(_.getRBrace)
          .getOrElse(element)
      case elem => elem
    }
    line(lastElement)
  }

  override def columnEnd(element: PsiElement): Option[Int] = {
    val lastElement = element match {
      case namedFn: KtNamedFunction =>
        Option(namedFn.getBodyBlockExpression)
          .map(_.getRBrace)
          .getOrElse(element)
      case elem => elem
    }
    column(lastElement)
  }

  override def offsetSource: Option[OffsetUtils.OffsetSourceType] = AstCreator.offsetSource(disableFileContent)

  override def unadjustedOffset(element: PsiElement): Option[(Int, Int)] = AstCreator.psiOffsets(element)

  protected def getName(node: NewImport): String = {
    val isWildcard = node.isWildcard.getOrElse(false)
    if (isWildcard) Constants.WildcardImportName
    else node.importedEntity.getOrElse("")
  }

  private def storeInDiffGraph(ast: Ast): Unit = {
    Ast.storeInDiffGraph(ast, diffGraph)

    for {
      bindingInfo <- bindingInfoQueue ++ lambdaBindingInfoQueue
      _ = diffGraph.addNode(bindingInfo.node)
      (src, dst, label) <- bindingInfo.edgeMeta
    } diffGraph.addEdge(src, dst, label)

    closureBindingDefQueue.foreach { case ClosureBindingDef(node, captureEdgeTo, refEdgeTo) =>
      diffGraph.addNode(node)
      captureEdgeTo.foreach(diffGraph.addEdge(_, node, EdgeTypes.CAPTURE))
      diffGraph.addEdge(node, refEdgeTo, EdgeTypes.REF)
    }
  }

  protected def ktTokenToOperator(forPostfixExpr: Boolean): PartialFunction[KtToken, String] = {
    val postfixKtTokenToOperator: PartialFunction[KtToken, String] = {
      case KtTokens.EXCLEXCL   => Operators.notNullAssert
      case KtTokens.MINUSMINUS => Operators.postDecrement
      case KtTokens.PLUSPLUS   => Operators.postIncrement
    }
    val prefixKtTokenToOperator: PartialFunction[KtToken, String] = {
      case KtTokens.EXCL       => Operators.logicalNot
      case KtTokens.MINUSMINUS => Operators.preDecrement
      case KtTokens.MINUS      => Operators.minus
      case KtTokens.PLUS       => Operators.plus
      case KtTokens.PLUSPLUS   => Operators.preIncrement
    }
    if (forPostfixExpr) postfixKtTokenToOperator
    else prefixKtTokenToOperator
  }

  protected def astWithRefEdgeMaybe(lookupName: String, srcNode: NewNode): Ast = {
    scope.lookupVariable(lookupName) match {
      case Some(n) => Ast(srcNode).withRefEdge(srcNode, n)
      case None    => Ast(srcNode)
    }
  }

  protected def logDebugWithTestAndStackTrace(message: String): Unit = {
    val declString = debugScope.headOption.map(_.getText).getOrElse("Declaration scope empty")
    logger.debug(message + "\nIn declaration:\n" + declString + "\nStack trace to declaration:" + getStackTrace)
  }

  protected def logWarnWithTestAndStackTrace(message: String): Unit = {
    val declString = debugScope.headOption.map(_.getText).getOrElse("Declaration scope empty")
    logger.warn(message + "\nIn declaration:\n" + declString + "\nStack trace to declaration:" + getStackTrace)
  }

  private def getStackTrace: String = {
    val stackTrace = Thread.currentThread().getStackTrace
    var endIndex   = stackTrace.indexWhere(_.toString.contains("astsForDeclaration"))
    if (endIndex == -1) {
      endIndex = stackTrace.length
    }
    val partialStackTrace = stackTrace.slice(2, endIndex + 1)
    partialStackTrace.mkString("\n\t", "\n\t", "")
  }

  @tailrec
  final def astsForExpression(
    expr: KtExpression,
    annotations: Seq[KtAnnotationEntry] = Seq(),
    argTypeFallback: Option[KotlinType] = None
  ): Seq[Ast] = {
    expr match {
      case typedExpr: KtAnnotatedExpression =>
        astsForExpression(typedExpr.getBaseExpression, typedExpr.getAnnotationEntries.asScala.toSeq, argTypeFallback)
      case typedExpr: KtArrayAccessExpression       => Seq(astForArrayAccess(typedExpr, annotations))
      case typedExpr: KtAnonymousInitializer        => astsForExpression(typedExpr.getBody)
      case typedExpr: KtBinaryExpression            => astsForBinaryExpr(typedExpr, annotations)
      case typedExpr: KtBlockExpression             => Seq(astForBlock(typedExpr))
      case typedExpr: KtBinaryExpressionWithTypeRHS => Seq(astForBinaryExprWithTypeRHS(typedExpr, annotations))
      case typedExpr: KtBreakExpression             => Seq(astForBreak(typedExpr))
      case typedExpr: KtCallExpression              => astsForCall(typedExpr, annotations)
      case typedExpr: KtConstantExpression          => Seq(astForLiteral(typedExpr, annotations))
      case typedExpr: KtClass                       => Seq(astForClassOrObject(typedExpr, None, annotations))
      case typedExpr: KtClassLiteralExpression      => Seq(astForClassLiteral(typedExpr, annotations))
      case typedExpr: KtSafeQualifiedExpression     => astForQualifiedExpression(typedExpr, annotations)
      case typedExpr: KtContinueExpression          => Seq(astForContinue(typedExpr))
      // note: annotations are not currently (Kotlin 1.9.0) supported on destructuring declarations
      case typedExpr: KtDestructuringDeclaration => astsForDestructuringDeclaration(typedExpr)
      case typedExpr: KtDotQualifiedExpression   => astForQualifiedExpression(typedExpr, annotations)
      case typedExpr: KtDoWhileExpression        => Seq(astForDoWhile(typedExpr, annotations))
      case typedExpr: KtForExpression            => Seq(astForFor(typedExpr, annotations))
      case typedExpr: KtIfExpression             => Seq(astForIf(typedExpr, annotations))
      case typedExpr: KtIsExpression             => Seq(astForIsExpression(typedExpr, annotations))
      case typedExpr: KtLabeledExpression        =>
        astsForExpression(typedExpr.getBaseExpression, annotations, argTypeFallback)
      case typedExpr: KtLambdaExpression => Seq(astForLambda(typedExpr, annotations))
      case typedExpr: KtNameReferenceExpression if typedExpr.getReferencedNameElementType == KtTokens.IDENTIFIER =>
        Seq(astForNameReference(typedExpr, annotations))
      case _: KtNameReferenceExpression             => Seq()
      case typedExpr: KtCallableReferenceExpression =>
        Seq(astForCallableReferenceExpression(typedExpr, annotations, argTypeFallback))
      case typedExpr: KtObjectLiteralExpression => Seq(astForObjectLiteralExpr(typedExpr, annotations))
      case typedExpr: KtParenthesizedExpression =>
        astsForExpression(typedExpr.getExpression, annotations, argTypeFallback)
      case typedExpr: KtPostfixExpression             => Seq(astForPostfixExpression(typedExpr, annotations))
      case typedExpr: KtPrefixExpression              => Seq(astForPrefixExpression(typedExpr, annotations))
      case typedExpr: KtProperty if typedExpr.isLocal =>
        astsForProperty(typedExpr, annotations ++ typedExpr.getAnnotationEntries.asScala.toSeq)
      case typedExpr: KtReturnExpression         => Seq(astForReturnExpression(typedExpr))
      case typedExpr: KtStringTemplateExpression => Seq(astForStringTemplate(typedExpr, annotations))
      case typedExpr: KtSuperExpression          => Seq(astForSuperExpression(typedExpr, annotations))
      case typedExpr: KtThisExpression           => Seq(astForThisExpression(typedExpr, annotations))
      case typedExpr: KtThrowExpression          => Seq(astForThrowExpression(typedExpr, annotations))
      case typedExpr: KtTryExpression            => Seq(astForTry(typedExpr, annotations))
      case typedExpr: KtWhenExpression           => Seq(astForWhen(typedExpr, annotations))
      case typedExpr: KtWhileExpression          => Seq(astForWhile(typedExpr, annotations))
      case typedExpr: KtNamedFunction if Option(typedExpr.getName).isEmpty =>
        Seq(astForAnonymousFunction(typedExpr, annotations))
      case typedExpr: KtNamedFunction =>
        logger.debug(
          s"Creating empty AST node for unknown expression `${typedExpr.getClass}` with text `${typedExpr.getText}`."
        )
        Seq(astForUnknown(typedExpr, annotations))
      case null =>
        logDebugWithTestAndStackTrace("Received null expression! Skipping...")
        Seq()
      case unknownExpr =>
        logger.debug(
          s"Creating empty AST node for unknown expression `${unknownExpr.getClass}` with text `${unknownExpr.getText}`."
        )
        Seq(astForUnknown(unknownExpr, annotations))
    }
  }

  private def astForFile(fileWithMeta: KtFileWithMeta): Ast = {
    val ktFile = fileWithMeta.f

    val importDirectives = ktFile.getImportList.getImports.asScala
    val importAsts       = importDirectives.toList.map(astForImportDirective)

    val packageName   = ktFile.getPackageFqName.toString
    val namespaceName =
      if (packageName == Constants.Root) NamespaceTraversal.globalNamespaceName else packageName
    val namespaceFullName = AstCreator.namespaceBlockFullName(relativizedPath, packageName)
    val node              = namespaceBlockNode(fileWithMeta.f, namespaceName, namespaceFullName, relativizedPath)
    methodAstParentStack.push(node)

    val name                       = NamespaceTraversal.globalNamespaceName
    val fakeGlobalTypeDeclFullName = AstCreator.fakeGlobalTypeDeclFullName(relativizedPath, packageName)
    val fakeGlobalMethodFullName   = s"$fakeGlobalTypeDeclFullName.global"
    val fakeGlobalTypeDecl         =
      typeDeclNode(
        ktFile,
        name,
        fakeGlobalTypeDeclFullName,
        relativizedPath,
        name,
        NodeTypes.NAMESPACE_BLOCK,
        namespaceFullName
      )
    methodAstParentStack.push(fakeGlobalTypeDecl)

    val fakeGlobalMethod =
      methodNode(
        ktFile,
        name,
        name,
        fakeGlobalMethodFullName,
        None,
        relativizedPath,
        Option(NodeTypes.TYPE_DECL),
        Option(fakeGlobalTypeDeclFullName)
      )
    methodAstParentStack.push(fakeGlobalMethod)
    scope.pushNewScope(fakeGlobalMethod)

    val blockNode_   = blockNode(ktFile, "<empty>", registerType(TypeConstants.Any))
    val methodReturn = methodReturnNode(ktFile, TypeConstants.Any)

    val declarationsAsts = ktFile.getDeclarations.asScala.flatMap(astsForDeclaration)
    val fileNode         = NewFile().name(fileWithMeta.relativizedPath)
    if (!disableFileContent) {
      fileNode.content(fileWithMeta.f.getText)
    }
    val lambdaTypeDecls =
      lambdaBindingInfoQueue.flatMap(_.edgeMeta.collect { case (node: NewTypeDecl, _, _) => Ast(node) })

    methodAstParentStack.pop()

    val allDeclarationAsts = declarationsAsts ++ lambdaAstQueue ++ lambdaTypeDecls.distinct
    val fakeTypeDeclAst    =
      Ast(fakeGlobalTypeDecl)
        .withChild(
          methodAst(fakeGlobalMethod, Seq.empty, blockAst(blockNode_, allDeclarationAsts.toList), methodReturn)
        )
    val namespaceBlockAst =
      Ast(node).withChildren(importAsts).withChild(fakeTypeDeclAst)
    Ast(fileNode).withChildren(Seq(namespaceBlockAst))
  }

  def astsForDeclaration(decl: KtDeclaration): Seq[Ast] = {
    debugScope.push(decl)
    val result =
      try {
        decl match {
          case c: KtClass                => Seq(astForClassOrObject(c))
          case o: KtObjectDeclaration    => Seq(astForClassOrObject(o))
          case n: KtNamedFunction        => Seq(astForMethod(n))
          case t: KtTypeAlias            => Seq(astForTypeAlias(t))
          case s: KtSecondaryConstructor => Seq(astForUnknown(s))
          case p: KtProperty             => astsForProperty(p)
          case unhandled                 =>
            logger.error(
              s"Unknown declaration type encountered in this file `$relativizedPath` with text `${unhandled.getText}` and class `${unhandled.getClass}`!"
            )
            Seq()
        }
      } catch {
        case NonFatal(exception) =>
          logger.warn(
            s"Caught exception while processing decl in this file `$relativizedPath`:\n${decl.getText}",
            exception
          )
          Seq()
      }
    debugScope.pop()
    result
  }

  def astForUnknown(expr: KtExpression, annotations: Seq[KtAnnotationEntry] = Seq()): Ast = {
    val node = unknownNode(expr, Option(expr).map(code).getOrElse(Constants.CodePropUndefinedValue))
    Ast(node)
      .withChildren(annotations.map(astForAnnotationEntry))
  }

  protected def assignmentAstForDestructuringEntry(
    entry: KtDestructuringDeclarationEntry,
    rhsBaseAst: Ast,
    componentIdx: Integer
  ): Ast = {
    val entryTypeFullName = registerType(
      bindingUtils
        .getVariableDesc(entry)
        .flatMap(desc => nameRenderer.typeFullName(desc.getType))
        .getOrElse(TypeConstants.Any)
    )
    val assignmentLHSNode = identifierNode(entry, entry.getText, entry.getText, entryTypeFullName)
    val assignmentLHSAst  = astWithRefEdgeMaybe(assignmentLHSNode.name, assignmentLHSNode)

    val desc         = bindingUtils.getCalledFunctionDesc(entry)
    val descFullName = desc
      .flatMap(nameRenderer.descFullName)
      .getOrElse(s"${Defines.UnresolvedNamespace}${Constants.ComponentNPrefix}$componentIdx")
    val signature = desc
      .flatMap(nameRenderer.funcDescSignature)
      .getOrElse(s"${Defines.UnresolvedSignature}()")
    val fullName = nameRenderer.combineFunctionFullName(descFullName, signature)

    val componentNCallCode =
      s"${rhsBaseAst.root.get.asInstanceOf[ExpressionNew].code}.${Constants.ComponentNPrefix}$componentIdx()"
    val componentNCallNode = callNode(
      entry,
      componentNCallCode,
      s"${Constants.ComponentNPrefix}$componentIdx",
      fullName,
      DispatchTypes.DYNAMIC_DISPATCH,
      Some(signature),
      Some(entryTypeFullName)
    )

    val componentNAst =
      callAst(componentNCallNode, Seq(), Option(rhsBaseAst))

    val assignmentCallNode =
      operatorCallNode(entry, shortenCode(s"${entry.getText} = $componentNCallCode"), Operators.assignment, None)
    callAst(assignmentCallNode, List(assignmentLHSAst, componentNAst))
  }

  protected def astDerivedFullNameWithSignature(expr: KtQualifiedExpression, argAsts: List[Ast]): (String, String) = {
    val astDerivedMethodFullName = expr.getSelectorExpression match {
      case expression: KtCallExpression =>
        val shortName = expression.getCalleeExpression.getText
        s"${receiverNamespace(expr)}.$shortName"
      case _: KtNameReferenceExpression =>
        Operators.fieldAccess
      case _ =>
        // TODO: add more test cases for this scenario
        ""
    }

    val astDerivedSignature = s"${Defines.UnresolvedSignature}(${argAsts.size})"
    (astDerivedMethodFullName, astDerivedSignature)
  }

  private def receiverNamespace(expr: KtQualifiedExpression): String = {
    val receiver     = expr.getReceiverExpression
    val importedName = receiver match {
      case nameRef: KtNameReferenceExpression =>
        val receiverName = nameRef.getText
        nameRef.getContainingKtFile.getImportList.getImports.asScala.collectFirst {
          case directive if Option(directive.getImportedName).map(_.toString).contains(receiverName) =>
            Option(directive.getImportPath).map(_.getPathStr)
        }.flatten
      case _ => None
    }

    exprTypeFullName(receiver).orElse(importedName).getOrElse(Defines.UnresolvedNamespace)
  }

  protected def astsForKtCallExpressionArguments(callExpr: KtCallElement): List[Ast] = {
    val calledFuncDesc = bindingUtils.getCalledFunctionDesc(callExpr.getCalleeExpression)

    withIndex(callExpr.getValueArguments.asScala.toSeq) { case (arg, idx) =>
      val argumentNameMaybe = Option(arg.getArgumentName).map(_.getReferenceExpression.getText)
      val argumentTypeMaybe = calledFuncDesc
        .flatMap { funcDesc =>
          val params = funcDesc.getValueParameters.asScala.toList
          if (idx - 1 < params.size) {
            Some(params(idx - 1).getType)
          } else {
            None
          }
        }

      val argAsts = astsForExpression(arg.getArgumentExpression, argTypeFallback = argumentTypeMaybe)
      argAsts.lastOption.flatMap(_.root).collect { case node: ExpressionNew =>
        withArgumentName(node, argumentNameMaybe)
      }
      argAsts
    }.flatten.toList
  }

  protected def selectorExpressionArgAsts(expr: KtQualifiedExpression): List[Ast] = {
    val callExpr = expr.getSelectorExpression.asInstanceOf[KtCallExpression]
    astsForKtCallExpressionArguments(callExpr)
  }

  protected def modifierTypeForVisibility(visibility: DescriptorVisibility): String = {
    if (visibility.toString == DescriptorVisibilities.PUBLIC.toString)
      ModifierTypes.PUBLIC
    else if (visibility.toString == DescriptorVisibilities.PRIVATE.toString)
      ModifierTypes.PRIVATE
    else if (visibility.toString == DescriptorVisibilities.PROTECTED.toString)
      ModifierTypes.PROTECTED
    else if (visibility.toString == DescriptorVisibilities.INTERNAL.toString)
      ModifierTypes.INTERNAL
    else "UNKNOWN"
  }

  protected def addToLambdaBindingInfoQueue(
    bindingNode: NewBinding,
    typeDecl: NewTypeDecl,
    methodNode: NewMethod
  ): Unit = {
    lambdaBindingInfoQueue.prepend(
      BindingInfo(bindingNode, Seq((typeDecl, bindingNode, EdgeTypes.BINDS), (bindingNode, methodNode, EdgeTypes.REF)))
    )
  }

  protected def exprTypeFullName(expr: KtExpression): Option[String] = {
    bindingUtils.getExprType(expr).flatMap(nameRenderer.typeFullName)
  }

  private def userTypeName(userType: KtUserType): Option[String] = {
    Option(userType.getReferencedName).map { referencedName =>
      Option(userType.getQualifier).flatMap(userTypeName) match {
        case Some(qualifierName) => s"$qualifierName.$referencedName"
        case None                => referencedName
      }
    }
  }

  private def typeElementName(typeElement: KtTypeElement): Option[String] = {
    typeElement match {
      case userType: KtUserType         => userTypeName(userType)
      case nullableType: KtNullableType => Option(nullableType.getInnerType).flatMap(typeElementName)
      case _                            => None
    }
  }

  private def typeReferenceName(typeRef: KtTypeReference): Option[String] = {
    if (typeRef == null) { None }
    else { Option(typeRef.getTypeElement).flatMap(typeElementName) }
  }

  private def importedSimpleName(directive: KtImportDirective): Option[String] = {
    Option(directive.getAliasName).orElse(Option(directive.getImportedName).map(_.toString))
  }

  protected def fullNameByImportPath(typeRef: KtTypeReference, file: KtFile): Option[String] = {
    typeReferenceName(typeRef).flatMap { typeName =>
      val rootName = typeName.takeWhile(_ != '.')
      file.getImportList.getImports.asScala.collectFirst {
        case directive
            if !directive.isAllUnder && directive.getImportPath != null &&
              importedSimpleName(directive).contains(rootName) =>
          directive.getImportPath.getPathStr + typeName.substring(rootName.length)
      }
    }
  }

  protected def unresolvedTypeReferenceFullName(typeRef: KtTypeReference): Option[String] = {
    typeReferenceName(typeRef).map { typeName =>
      if (typeName.contains('.')) { typeName }
      else { s"${Defines.UnresolvedNamespace}.$typeName" }
    }
  }
}
