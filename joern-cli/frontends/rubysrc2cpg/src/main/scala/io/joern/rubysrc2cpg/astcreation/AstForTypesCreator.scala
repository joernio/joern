package io.joern.rubysrc2cpg.astcreation

import io.joern.rubysrc2cpg.astcreation.RubyIntermediateAst.{TypeDeclaration, *}
import io.joern.rubysrc2cpg.datastructures.{
  BlockScope,
  MethodScope,
  MethodVisibilityKey,
  ModuleScope,
  NamespaceScope,
  TypeScope
}
import io.joern.rubysrc2cpg.passes.Defines
import io.joern.x2cpg.{Ast, ValidationMode}
import io.shiftleft.codepropertygraph.generated.nodes.*
import io.shiftleft.codepropertygraph.generated.{
  DispatchTypes,
  EdgeTypes,
  EvaluationStrategies,
  ModifierTypes,
  NodeTypes,
  Operators
}

import scala.collection.immutable.List
import scala.collection.mutable

trait AstForTypesCreator(implicit withSchemaValidation: ValidationMode) { this: AstCreator =>

  protected def astForClassDeclaration(node: RubyExpression & TypeDeclaration): Seq[Ast] = {
    node.name match {
      case name: SimpleIdentifier => astForSimpleNamedClassDeclaration(node, name)
      case name                   =>
        logger.warn(s"Qualified class names are not supported yet: ${name.text} ($relativeFileName), skipping")
        astForUnknown(node) :: Nil
    }
  }

  private def getBaseClassName(node: RubyExpression): String = {
    node match {
      case simpleIdentifier: SimpleIdentifier =>
        simpleIdentifier.text
      case _: SelfIdentifier =>
        Defines.Self
      case qualifiedBaseClass: MemberAccess =>
        qualifiedBaseClass.text.replace("::", ".")
      case qualifiedBaseClass: MemberCall =>
        qualifiedBaseClass.text.replace("::", ".")
      case x =>
        logger.warn(
          s"Base class names of type ${x.getClass} are not supported yet: ${code(node)} ($relativeFileName), returning string as-is"
        )
        x.text
    }
  }

  private def astForSimpleNamedClassDeclaration(
    node: RubyExpression & TypeDeclaration,
    nameIdentifier: SimpleIdentifier
  ): Seq[Ast] = {
    val className    = nameIdentifier.text
    val inheritsFrom = node.baseClass.map(getBaseClassName).toList
    pushAccessModifier(ModifierTypes.PUBLIC)

    /** Pushes new NamespaceScope onto scope stack and populates AST_PARENT_FULL_NAME and AST_PARENT_TYPE for TypeDecls
      * that are declared in a namespace
      * @param typeDecl
      *   \- TypeDecl node
      * @param astParentFullName
      *   \- Fullname of AstParent
      * @return
      *   typeDecl node with updated fields
      */
    def populateAstParentValues(typeDecl: NewTypeDecl, astParentFullName: String): NewTypeDecl = {
      val namespaceBlockFullName = s"${scope.surroundingScopeFullName.getOrElse("")}.$astParentFullName"
      scope.pushNewScope(NamespaceScope(namespaceBlockFullName))

      val namespaceBlock =
        NewNamespaceBlock().name(astParentFullName).fullName(namespaceBlockFullName).filename(relativeFileName)

      diffGraph.addNode(namespaceBlock)

      fileNode.foreach(diffGraph.addEdge(_, namespaceBlock, EdgeTypes.AST))

      typeDecl.astParentFullName(namespaceBlockFullName)
      typeDecl.astParentType(NodeTypes.NAMESPACE_BLOCK)

      typeDecl.fullName(computeFullName(className))
      typeDecl
    }

    val (typeDecl, classFullName, shouldPopAdditionalScope) = node match {
      case x: NamespaceDeclaration if x.namespaceParts.isDefined =>
        val className    = nameIdentifier.text
        val typeDeclTemp = typeDeclNode(
          node = node,
          name = className,
          fullName = Defines.Any,
          filename = relativeFileName,
          code = code(node),
          inherits = inheritsFrom,
          alias = None
        )
        populateAstParentValues(typeDeclTemp, x.namespaceParts.get.mkString("."))
        val classFullName = typeDeclTemp.fullName

        (typeDeclTemp, classFullName, true)
      case node =>
        val classFullName = node match {
          case _: AnonymousTypeDeclaration =>
            className // AnonTypeDecl's fullNames are already created via the scope object
          case _ => computeFullName(className)
        }
        val typeDeclTemp = typeDeclNode(
          node = node,
          name = className,
          fullName = classFullName,
          filename = relativeFileName,
          code = code(node),
          inherits = inheritsFrom,
          alias = None
        )
        scope.surroundingAstLabel.foreach(typeDeclTemp.astParentType(_))
        scope.surroundingScopeFullName.foreach(typeDeclTemp.astParentFullName(_))
        (typeDeclTemp, classFullName, false)
    }

    /*
      In Ruby, there are semantic differences between the ordinary class and singleton class (think "meta" class in
      Python). Similar to how Java allows both static and dynamic methods/fields/etc. within the same type declaration,
      Ruby allows `self` methods and @@ fields to be defined alongside ordinary methods and @ fields. However, both
      classes are more dynamic and have separate behaviours in Ruby and we model it as such.

      To signify the singleton type, we add the <class> tag.
     */
    val singletonTypeDecl = typeDecl.copy
      .name(s"$className<class>")
      .fullName(s"$classFullName<class>")
      .inheritsFromTypeFullName(inheritsFrom.map(x => s"$x<class>"))

    val classBody     = node.body.asInstanceOf[StatementList]
    val visibilityMap = computeVisibilityMap(classBody)

    val (classModifiers, singletonModifiers) = node match {
      case _: ModuleDeclaration =>
        scope.pushNewScope(ModuleScope(classFullName, visibilityMap))
        (
          ModifierTypes.VIRTUAL :: Nil map (modifierNode(node, _)) map Ast.apply,
          ModifierTypes.VIRTUAL :: ModifierTypes.FINAL :: Nil map (modifierNode(node, _)) map Ast.apply
        )
      case _: TypeDeclaration =>
        scope.pushNewScope(TypeScope(classFullName, List.empty, visibilityMap))
        (
          ModifierTypes.VIRTUAL :: Nil map (modifierNode(node, _)) map Ast.apply,
          ModifierTypes.VIRTUAL :: Nil map (modifierNode(node, _)) map Ast.apply
        )
    }

    val statementsToForwardUpTheAst                          = mutable.ArrayBuffer.empty[Ast]
    def separateStatementsFromBody(ss: List[RubyExpression]) = {
      // There may be additional expression nodes introduced from nodes such as type decls, so we must
      // re-distribute these back into the <body> method
      ss.flatMap {
        case t: TypeDeclaration =>
          val (typeDeclAsts, other) = astsForStatement(t).partition(_.root.exists(_.isInstanceOf[NewTypeDecl]))
          statementsToForwardUpTheAst.addAll(other)
          typeDeclAsts
        case n => astsForStatement(n)
      }
    }

    val classBodyAsts = {
      val bodyAsts = separateStatementsFromBody(classBody.statements)
      if (scope.shouldGenerateDefaultConstructor && this.parseLevel == AstParseLevel.FULL_AST) {
        val bodyStart  = classBody.span.spanStart()
        val initBody   = StatementList(List())(bodyStart)
        val methodDecl = astForMethodDeclaration(MethodDeclaration(Defines.Initialize, List(), initBody)(bodyStart))
        methodDecl ++ bodyAsts
      } else {
        bodyAsts
      }
    }

    val fields = node match {
      case classDecl: ClassDeclaration   => classDecl.fields
      case moduleDecl: ModuleDeclaration => moduleDecl.fields
      case _                             => Seq.empty
    }
    val (fieldTypeMemberNodes, fieldSingletonMemberNodes) = fields
      .map { x =>
        val name = code(x)
        x.isInstanceOf[InstanceFieldIdentifier] -> Ast(memberNode(x, name, name, Defines.Any))
      }
      .partition(_._1)

    scope.popScope()

    if (scope.surroundingAstLabel.contains(NodeTypes.TYPE_DECL)) {
      val typeDeclMember = NewMember()
        .name(className)
        .code(className)
        .dynamicTypeHintFullName(Seq(s"$classFullName<class>"))
      scope.surroundingScopeFullName.map(x => s"$x<class>").foreach { tfn =>
        typeDeclMember.astParentFullName(tfn)
        typeDeclMember.astParentType(NodeTypes.TYPE_DECL)
      }
      diffGraph.addNode(typeDeclMember)
    }

    val prefixAst   = createTypeRefPointer(typeDecl)
    val typeDeclAst = Ast(typeDecl)
      .withChildren(classModifiers)
      .withChildren(fieldTypeMemberNodes.map(_._2))
      .withChildren(classBodyAsts)
    val singletonTypeDeclAst =
      Ast(singletonTypeDecl)
        .withChildren(singletonModifiers)
        .withChildren(fieldSingletonMemberNodes.map(_._2))
    val bodyMemberCallAst =
      node.bodyMemberCall match {
        case Some(bodyMemberCall) => astForTypeDeclBodyCall(bodyMemberCall, classFullName)
        case None                 => Ast()
      }

    (typeDeclAst :: singletonTypeDeclAst :: Nil).foreach(Ast.storeInDiffGraph(_, diffGraph))

    if (shouldPopAdditionalScope) { scope.popScope() }
    popAccessModifier()
    prefixAst :: bodyMemberCallAst :: statementsToForwardUpTheAst.toList
  }

  private def astForTypeDeclBodyCall(node: TypeDeclBodyCall, typeFullName: String): Ast = {
    val callAst = astForMemberCall(node.toMemberCall, isStatic = true)
    callAst.nodes.collectFirst {
      case c: NewCall if c.name == Defines.TypeDeclBody => c.methodFullName(s"$typeFullName.${Defines.TypeDeclBody}")
    }
    callAst
  }

  private def createTypeRefPointer(typeDecl: NewTypeDecl): Ast = {
    if (scope.isSurroundedByProgramScope) {
      // We aim to preserve whether it's a `class` or `module` in the `code` property
      val typeRefCode = s"${typeDecl.code.strip().takeWhile(_ != ' ')} ${typeDecl.name} (...)"
      val typeRefNode = Ast(
        NewTypeRef()
          .code(typeRefCode)
          .typeFullName(s"${typeDecl.fullName}<class>") // Everything will be dispatched on the singleton
          .lineNumber(typeDecl.lineNumber)
          .columnNumber(typeDecl.columnNumber)
      )

      val typeRefIdent = {
        val self = NewIdentifier().name(Defines.Self).code(Defines.Self).typeFullName(Defines.Any)
        val fi   = NewFieldIdentifier()
          .code(typeDecl.name)
          .canonicalName(typeDecl.name)
          .lineNumber(typeDecl.lineNumber)
          .columnNumber(typeDecl.columnNumber)
        val fieldAccess = NewCall()
          .name(Operators.fieldAccess)
          .code(s"${Defines.Self}.${typeDecl.name}")
          .methodFullName(Operators.fieldAccess)
          .dispatchType(DispatchTypes.STATIC_DISPATCH)
          .typeFullName(Defines.Any)
        val selfAst = scope
          .lookupVariable(Defines.Self)
          .map(selfParam => Ast(self).withRefEdge(self, selfParam))
          .getOrElse(Ast(self))
        callAst(fieldAccess, Seq(selfAst, Ast(fi)))
      }
      astForAssignment(typeRefIdent, typeRefNode, typeDecl.lineNumber, typeDecl.columnNumber)
    } else {
      Ast()
    }
  }

  protected def astsForFieldDeclarations(node: FieldsDeclaration): Seq[Ast] = {
    node.fieldNames.flatMap(astsForSingleFieldDeclaration(node, _))
  }

  private def astsForSingleFieldDeclaration(node: FieldsDeclaration, nameNode: RubyExpression): Seq[Ast] = {
    nameNode match {
      case nameAsSymbol: StaticLiteral if nameAsSymbol.isSymbol =>
        val fieldName   = nameAsSymbol.innerText.prepended('@')
        val memberNode_ = memberNode(nameAsSymbol, fieldName, code(node), Defines.Any)
        val memberAst   = Ast(memberNode_)
        val getterAst   = Option.when(node.hasGetter)(astForGetterMethod(node, fieldName)).getOrElse(Nil)
        val setterAst   = Option.when(node.hasSetter)(astForSetterMethod(node, fieldName)).getOrElse(Nil)
        Seq(memberAst) ++ getterAst ++ setterAst
      case nameAsIdent: SimpleIdentifier =>
        val fieldName   = nameAsIdent.span.text.prepended('@')
        val memberNode_ = memberNode(nameAsIdent, fieldName, code(node), Defines.Any)
        val memberAst   = Ast(memberNode_)
        val getterAst   = Option.when(node.hasGetter)(astForGetterMethod(node, fieldName)).getOrElse(Nil)
        val setterAst   = Option.when(node.hasSetter)(astForSetterMethod(node, fieldName)).getOrElse(Nil)
        Seq(memberAst) ++ getterAst ++ setterAst
      case _ =>
        logger.warn(
          s"Unsupported field declaration: ${nameNode.text} (${nameNode.getClass}) (${this.relativeFileName}), skipping"
        )
        Seq()
    }
  }

  // creates a `def <name>() { return <fieldName> }` METHOD, for <fieldName> = @<name>.
  private def astForGetterMethod(node: FieldsDeclaration, fieldName: String): Seq[Ast] = {
    val name       = fieldName.drop(1)
    val code       = s"def $name (...)"
    val methodDecl = MethodDeclaration(
      name,
      Nil,
      StatementList(InstanceFieldIdentifier()(node.span.spanStart(fieldName)) :: Nil)(
        node.span.spanStart(s"return $fieldName")
      )
    )(node.span.spanStart(code))
    astForMethodDeclaration(methodDecl, useSurroundingTypeFullName = true)
  }

  // creates a `def <name>=(x) { <fieldName> = x }` METHOD, for <fieldName> = @<name>
  private def astForSetterMethod(node: FieldsDeclaration, fieldName: String): Seq[Ast] = {
    val name       = fieldName.drop(1) + "="
    val code       = s"def $name (...)"
    val assignment = SingleAssignment(
      InstanceFieldIdentifier()(node.span.spanStart(fieldName)),
      "=",
      SimpleIdentifier()(node.span.spanStart("x"))
    )(node.span.spanStart(s"$fieldName = x"))
    val methodDecl = MethodDeclaration(
      name,
      MandatoryParameter("x")(node.span.spanStart("x")) :: Nil,
      StatementList(assignment :: Nil)(node.span.spanStart(s"return $fieldName"))
    )(node.span.spanStart(code))
    astForMethodDeclaration(methodDecl, useSurroundingTypeFullName = true)
  }

  private def computeVisibilityMap(classBody: StatementList): Map[MethodVisibilityKey, String] = {
    def accessModifierType(node: AccessModifier): String = node match {
      case _: PublicModifier    => ModifierTypes.PUBLIC
      case _: PrivateModifier   => ModifierTypes.PRIVATE
      case _: ProtectedModifier => ModifierTypes.PROTECTED
    }

    val allStatements = classBody.statements
      .flatMap {
        case m: MethodDeclaration if m.methodName == Defines.TypeDeclBody =>
          m.body.asInstanceOf[StatementList].statements
        case other => other :: Nil
      }
      .sortBy(el => (el.line.getOrElse(0), el.column.getOrElse(0)))

    def visibilityKey(node: ProcedureDeclaration): MethodVisibilityKey = {
      val isSingleton = node match {
        case _: MethodDeclaration => false
        case _                    => true
      }
      MethodVisibilityKey(node.methodName, isSingleton)
    }

    var currentModifier = ModifierTypes.PUBLIC
    val visibilityMap   = mutable.LinkedHashMap.empty[MethodVisibilityKey, String]

    allStatements.foreach {
      case node: AccessModifier if node.arguments.isEmpty =>
        currentModifier = accessModifierType(node)
      case node: AccessModifier =>
        val modifier = accessModifierType(node)
        node.arguments.foreach {
          case proc: ProcedureDeclaration => visibilityMap.put(visibilityKey(proc), modifier)
          case lit: StaticLiteral         => visibilityMap.put(MethodVisibilityKey(symbolName(lit), false), modifier)
          case arr: ArrayLiteral          =>
            arr.elements.foreach(el => visibilityMap.put(MethodVisibilityKey(symbolName(el), false), modifier))
          case _ =>
        }
      case node: MethodAccessModifier =>
        val modifier = node match {
          case _: PrivateMethodModifier => ModifierTypes.PRIVATE
          case _: PublicMethodModifier  => ModifierTypes.PUBLIC
        }
        node.arguments.foreach {
          case proc: ProcedureDeclaration => visibilityMap.put(visibilityKey(proc), modifier)
          case lit: StaticLiteral         => visibilityMap.put(MethodVisibilityKey(symbolName(lit), true), modifier)
          case arr: ArrayLiteral          =>
            arr.elements.foreach(el => visibilityMap.put(MethodVisibilityKey(symbolName(el), true), modifier))
          case _ =>
        }
      case node: ProcedureDeclaration if !visibilityMap.contains(visibilityKey(node)) =>
        visibilityMap.put(visibilityKey(node), currentModifier)
      case _ =>
    }
    visibilityMap.toMap
  }

}
