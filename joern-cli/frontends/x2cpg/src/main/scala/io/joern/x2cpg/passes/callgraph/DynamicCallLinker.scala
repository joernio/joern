package io.joern.x2cpg.passes.callgraph

import io.joern.x2cpg.Defines.{DynamicCallUnknownFullName, VirtualBaseTag}
import io.shiftleft.codepropertygraph.generated.DispatchTypes
import io.shiftleft.codepropertygraph.generated.Languages
import io.shiftleft.codepropertygraph.generated.EdgeTypes
import io.shiftleft.codepropertygraph.generated.PropertyNames
import io.shiftleft.codepropertygraph.generated.Cpg
import io.shiftleft.codepropertygraph.generated.Operators
import io.shiftleft.codepropertygraph.generated.nodes.{AstNode, Call, MethodRef}
import io.shiftleft.codepropertygraph.generated.nodes.Method
import io.shiftleft.codepropertygraph.generated.nodes.StoredNode
import io.shiftleft.codepropertygraph.generated.nodes.TypeDecl
import io.shiftleft.passes.CpgPass
import io.shiftleft.semanticcpg.language.*
import org.slf4j.Logger
import org.slf4j.LoggerFactory

import scala.collection.mutable
import scala.util.control.NonFatal

/** We compute the set of possible call-targets for each dynamic call, and add them as CALL edges to the graph, based on
  * call.methodFullName, method.name and method.signature, the inheritance hierarchy and the AST of typedecls and
  * methods.
  *
  * This pass intentionally ignores the vtable mechanism based on BINDING nodes but does check for an existing call edge
  * before adding one. It assumes non-circular inheritance, on pain of endless recursion / stack overflow.
  *
  * Based on the algorithm by Jang, Dongseok & Tatlock, Zachary & Lerner, Sorin. (2014). SAFEDISPATCH: Securing C++
  * Virtual Calls from Memory Corruption Attacks. 10.14722/ndss.2014.23287.
  */
class DynamicCallLinker(cpg: Cpg) extends CpgPass(cpg) {

  import DynamicCallLinker.*
  // Used to track potential method candidates for a given method fullname. Since our method full names contain the type
  // decl we don't need to specify an addition map to wrap this in. LinkedHashSets are used here to preserve order in
  // the best interest of reproducibility during debugging.
  private val validM = mutable.Map.empty[String, mutable.LinkedHashSet[String]]
  // Used for dynamic programming as subtree's don't need to be recalculated later
  private val subclassCache = mutable.Map.empty[String, mutable.LinkedHashSet[String]]
  // Used for O(1) lookups on methods that will work without indexManager
  private val typeMap = mutable.Map.empty[String, TypeDecl]
  // For linking loose method stubs that cannot be resolved by crawling parent types
  private val methodMap = mutable.Map.empty[String, Method]
  // Per class, its direct bases, each with whether it is virtual
  private val baseCache = mutable.Map.empty[String, List[(String, Boolean)]]
  // C and C++: per class and method name and signature, the class's subobjects as `subobjects` summarizes them
  private val subobjectCache = mutable.Map.empty[(String, String, String), Subobjects]

  // A C/C++ frontend binds a method that its class does not hold as an AST child (a member defined out of line), and
  // binds an override under the overridden method's signature where its own differs (an override of a member of a
  // class template instance), and its signatures may hold a `:`. For other frontends only a class's AST-child methods
  // count, and a call's full name is cut at its last `:`.
  private lazy val isC: Boolean =
    cpg.metaData.language.exists(language => language == Languages.NEWC || language == Languages.C)

  private def initMaps(): Unit = {
    cpg.typeDecl.foreach { typeDecl =>
      typeMap += (typeDecl.fullName -> typeDecl)
    }
    cpg.method
      .filter(m => !m.name.startsWith("<operator>"))
      .foreach { method => methodMap += (method.fullName -> method) }
  }

  /** Main method of enhancement - to be implemented by child class
    */
  override def run(dstGraph: DiffGraphBuilder): Unit = {
    // Perform early stopping in the case of no virtual calls
    if (!cpg.call.exists(_.dispatchType == DispatchTypes.DYNAMIC_DISPATCH)) {
      return
    }
    initMaps()
    // ValidM maps class C and method name N to the set of
    // func ptrs implementing N for C and its subclasses
    for {
      typeDecl <- cpg.typeDecl
      // a method defined outside its type's declaration (a C++ member defined out of line) is bound there, not its AST child
      method <- typeDecl._methodViaAstOut ++ typeDecl.bindsOut.flatMap(_.refOut).collectAll[Method].filter { bound =>
        // its own method, not an inherited or external one that its vtable lists, nor one of a nested class; a binding
        // may have no REF
        isC && !bound.isExternal && declaringTypeFullName(bound) == typeDecl.fullName && !bound._astIn.exists {
          case _: TypeDecl => true
          case _           => false
        }
      }
    } {
      val methodName = method.fullName
      val candidates = allSubclasses(typeDecl.fullName).flatMap { staticLookup(_, method) }
      validM.put(methodName, candidates)
    }

    subclassCache.clear()

    cpg.call.filter(_.dispatchType == DispatchTypes.DYNAMIC_DISPATCH).foreach { call =>
      try {
        linkDynamicCall(call, dstGraph)
      } catch {
        case NonFatal(exception) =>
          throw new RuntimeException(exception)
      }
    }
  }

  /** Returns the full name of the class whose member the method is: the method's full name without its name and
    * signature.
    */
  private def declaringTypeFullName(method: Method): String =
    method.fullName.stripSuffix(s":${method.signature}").stripSuffix(s".${method.name}")

  /** Recursively returns all the sub-types of the given type declaration. Does account for circular hierarchies.
    */
  private def allSubclasses(typDeclFullName: String): mutable.LinkedHashSet[String] =
    inheritanceTraversal(typDeclFullName, subclassCache, inSuperDirection = false)

  private def inheritanceTraversal(
    typDeclFullName: String,
    cache: mutable.Map[String, mutable.LinkedHashSet[String]],
    inSuperDirection: Boolean
  ): mutable.LinkedHashSet[String] = {
    cache.get(typDeclFullName) match {
      case Some(superClasses) => superClasses
      case None               =>
        val totalSuperclasses = (cpg.typeDecl
          .fullNameExact(typDeclFullName)
          .headOption match {
          case Some(curr) => inheritTraversal(curr, inSuperDirection)
          case None       => mutable.LinkedHashSet.empty
        }).map(_.fullName)
        cache.put(typDeclFullName, totalSuperclasses)
        totalSuperclasses
    }
  }

  private def inheritTraversal(
    cur: TypeDecl,
    inSuperDirection: Boolean,
    visitedNodes: mutable.LinkedHashSet[TypeDecl] = mutable.LinkedHashSet.empty
  ): mutable.LinkedHashSet[TypeDecl] = {
    if (visitedNodes.contains(cur)) return visitedNodes
    visitedNodes.addOne(cur)

    (if (inSuperDirection) cpg.typeDecl.fullNameExact(cur.fullName)._typeViaInheritsFromOut.referencedTypeDecl
     else cpg.typ.fullNameExact(cur.fullName).inheritsFromIn)
      .collectAll[TypeDecl]
      .to(mutable.LinkedHashSet) match {
      case classesToEval if classesToEval.isEmpty => visitedNodes
      case classesToEval                          =>
        classesToEval.flatMap(typDecl => inheritTraversal(typDecl, inSuperDirection, visitedNodes))
        visitedNodes
    }
  }

  /** Returns the method from a sub-class implementing a method for the given subclass.
    */
  private def staticLookup(subclass: String, method: Method): Option[String] =
    staticLookup(subclass, method.name, method.signature)

  /** Returns the class's method of the given name and signature: its own, or in C and C++ the one it binds.
    */
  private def staticLookup(subclass: String, name: String, signature: String): Option[String] = {
    typeMap.get(subclass) match {
      case Some(sc) =>
        sc._methodViaAstOut
          .nameExact(name)
          .and(_.signatureExact(signature))
          .map(_.fullName)
          .headOption
          // an override whose own signature differs from the overridden method's (in C++, an override of a member of a
          // class template instance) is bound under the overridden method's name and signature
          .orElse(
            (if (isC) sc.bindsOut else Iterator.empty)
              .filter(binding => binding.name == name && binding.signature == signature)
              .map(_.methodFullName)
              .find(methodMap.contains)
          )
      case None => None
    }
  }

  /** Returns the class's direct bases, each with whether it is virtual, which a frontend records as a tag on the class.
    */
  private def bases(typeDeclFullName: String): List[(String, Boolean)] =
    baseCache.getOrElseUpdate(
      typeDeclFullName,
      typeMap.get(typeDeclFullName).toList.flatMap { typeDecl =>
        val virtualBases = typeDecl._tagViaTaggedByOut.nameExact(VirtualBaseTag).value.toSet
        typeDecl._typeViaInheritsFromOut.l.flatMap { base =>
          base.referencedTypeDecl.fullName.map(_ -> virtualBases.contains(base.fullName))
        }
      }
    )

  /** Returns the methods of the given name and signature that the class inherits: on each path up the hierarchy, the
    * method of the first superclass that defines one. A method that such a superclass overrides is not one. Each comes
    * with the last virtual base on its path, if any.
    */
  private def nearestInheritedMethods(
    typeDeclFullName: String,
    name: String,
    signature: String
  ): List[(String, Option[String])] = {
    val visited = mutable.Set[(String, Option[String])]((typeDeclFullName, None))
    def lookup(fullName: String, virtualBase: Option[String]): List[(String, Option[String])] =
      bases(fullName).flatMap { case (superClass, isVirtual) =>
        val lastVirtualBase = if (isVirtual) Some(superClass) else virtualBase
        if (!visited.add((superClass, lastVirtualBase))) Nil
        else
          staticLookup(superClass, name, signature) match {
            case Some(method) => List((method, lastVirtualBase))
            case None         => lookup(superClass, lastVirtualBase)
          }
      }
    lookup(typeDeclFullName, None).distinct
  }

  /** Returns the methods a call through the class may run of the method of the given name and signature, which the
    * class inherits: in each class X that is the class or derives from it, the final overriders of the inherited method
    * for each subobject of the class in X ([class.virtual]/2). Through a virtual base that X shares between several
    * bases, the final overrider can be in a class that does not derive from the call's class.
    */
  private def finalOverriders(typeDeclFullName: String, name: String, signature: String): List[String] = {
    val inherited = nearestInheritedMethods(typeDeclFullName, name, signature)
    if (inherited.isEmpty) return Nil
    allSubclasses(typeDeclFullName).toList.flatMap { mostDerived =>
      val layout = subobjects(mostDerived, name, signature)
      layout.ofClass.get(typeDeclFullName).toList.flatten.flatMap { case (root, definerAbove) =>
        inherited.flatMap { case (method, virtualBase) =>
          // The inherited method's subobject lies below the last virtual base on its path, or else below the root of
          // the call's class's subobject. With no final overrider above that root, it is the topmost definer on the way
          // down to the inherited method.
          val overridersAbove = layout.overridersAbove(virtualBase.getOrElse(root))
          if (overridersAbove.nonEmpty) overridersAbove
          else if (virtualBase.isDefined) List(method)
          else List(definerAbove.getOrElse(method))
        }
      }
    }.distinct
  }

  /** Summarizes the subobjects of the class for the method of the given name and signature. A non-virtual base is a
    * subobject of each subobject that names it, and a virtual base is one subobject that all of them share
    * ([class.mi]/4). So each subobject lies below one root, the class itself or one of its virtual bases, through
    * non-virtual bases only. Two subobjects of a class with the same root and the same topmost definer of the method on
    * the way down from that root have the same final overriders, so the walk visits each such pair once.
    */
  private def subobjects(mostDerived: String, name: String, signature: String): Subobjects =
    subobjectCache.getOrElseUpdate(
      (mostDerived, name, signature), {
        val ofClass = mutable.LinkedHashMap.empty[String, mutable.LinkedHashSet[(String, Option[String])]]
        // per virtual base, the subobjects that name it, each by its root and topmost definer
        val namedBy = mutable.LinkedHashMap.empty[String, mutable.LinkedHashSet[(String, Option[String])]]
        val roots   = mutable.LinkedHashSet(mostDerived)
        def visit(root: String, fullName: String, definerAbove: Option[String]): Unit = {
          val definer = definerAbove.orElse(staticLookup(fullName, name, signature))
          if (ofClass.getOrElseUpdate(fullName, mutable.LinkedHashSet.empty).add((root, definer))) {
            bases(fullName).foreach {
              case (base, true) =>
                namedBy.getOrElseUpdate(base, mutable.LinkedHashSet.empty).add((root, definer))
                if (roots.add(base)) visit(base, base, None)
              case (base, false) => visit(root, base, definer)
            }
          }
        }
        visit(mostDerived, mostDerived, None)
        // A definer is a final overrider when no subobject that contains it defines the method too ([class.virtual]/2;
        // in name lookup the containing one dominates, [class.member.lookup]). Above a root, they are, for each
        // subobject that names it, the final overriders above its own root, or where there are none, its topmost
        // definer.
        val above                                       = mutable.Map.empty[String, List[String]]
        def overridersAbove(root: String): List[String] = above.get(root) match {
          case Some(overriders) => overriders
          case None             =>
            above.put(root, Nil) // a circular hierarchy ends here
            val overriders = namedBy
              .get(root)
              .toList
              .flatten
              .flatMap { case (namingRoot, definer) =>
                val further = overridersAbove(namingRoot)
                if (further.nonEmpty) further else definer.toList
              }
              .distinct
            above.put(root, overriders)
            overriders
        }
        Subobjects(ofClass, overridersAbove)
      }
    )

  private def resolveCallInSuperClasses(call: Call): Boolean = {
    if (!call.methodFullName.contains(":")) return false
    def split(str: String, n: Int) = (str.take(n), str.drop(n + 1))
    // the signature may hold a `:` of its own (a C++ conditional in a template argument)
    val (fullName, signature) =
      if (isC && call.signature.nonEmpty && call.methodFullName.endsWith(s":${call.signature}")) {
        (call.methodFullName.stripSuffix(s":${call.signature}"), call.signature)
      } else split(call.methodFullName, call.methodFullName.lastIndexOf(":"))
    val typeDeclFullName = fullName.stripSuffix(s".${call.name}")
    // The receiver's class defines the method: its targets are the method and its overrides in the class's subclasses,
    // which `validM` holds. A method of a superclass that it overrides is not one. Every class that holds a subobject
    // of the receiver's class derives from it, so a virtual base adds no target.
    if (validM.contains(call.methodFullName)) return true
    val candidates =
      if (isC) finalOverriders(typeDeclFullName, call.name, signature)
      else {
        // The receiver's class inherits the method: the targets are the method of the nearest superclasses that define
        // it and its overrides in the receiver's class's subclasses, not those in the superclasses' other subclasses.
        val candidateInheritedMethods =
          nearestInheritedMethods(typeDeclFullName, call.name, signature).map(_._1).distinct
        if (candidateInheritedMethods.isEmpty) Nil
        else
          candidateInheritedMethods ++
            allSubclasses(typeDeclFullName).toList.flatMap(staticLookup(_, call.name, signature))
      }
    if (candidates.nonEmpty) {
      validM.put(call.methodFullName, mutable.LinkedHashSet.from(candidates))
      true
    } else {
      false
    }
  }

  private def unpackMethodRefs(node: AstNode): Iterator[MethodRef] = node match {
    case m: MethodRef                               => Iterator(m)
    case c: Call if c.name == Operators.conditional =>
      (c.argumentOption(2).iterator ++ c.argumentOption(3).iterator).flatMap(unpackMethodRefs)
    case c: Call if c.name == Operators.cast =>
      c.argumentOption(2).iterator.flatMap(unpackMethodRefs)
    case c: Call if c.name == Operators.addressOf =>
      c.argument.flatMap(unpackMethodRefs)
    case _ => Iterator.empty
  }

  /** Link dynamic calls (e.g. C {@code <operator>.pointerCall}) to methods named by {@code METHOD_REF} nodes in the
    * receiver AST (e.g. {@code cond ? f : g} before invocation). Additive only; vtable resolution still runs. A
    * {@code METHOD_REF} that MethodRefLinker could not resolve has no REF edge (no METHOD carries its full name) and is
    * skipped.
    */
  private def linkMethodsReferencedByReceiver(call: Call, dstGraph: DiffGraphBuilder): Unit = {
    val methods = call.receiver.flatMap(unpackMethodRefs).flatMap(_._refOut.collectAll[Method]).toList
    if (methods.isEmpty) return
    val linked = call._callOut.cast[Method].fullName.toSetImmutable
    methods.foreach { tgtM =>
      if (!linked.contains(tgtM.fullName)) {
        dstGraph.addEdge(call, tgtM, EdgeTypes.CALL)
      }
    }
  }

  private def linkDynamicCall(call: Call, dstGraph: DiffGraphBuilder): Unit = {
    linkMethodsReferencedByReceiver(call, dstGraph)
    // This call linker requires a method full name entry
    if (call.methodFullName.equals("<empty>") || call.methodFullName.equals(DynamicCallUnknownFullName)) return
    // Support for overriding
    resolveCallInSuperClasses(call)

    validM.get(call.methodFullName) match {
      case Some(tgts) =>
        val callsOut = call._callOut.cast[Method].fullName.toSetImmutable
        val tgtMs    = tgts.flatMap(destMethod => methodFullNameToNode(destMethod)).toSet
        // Non-overridden methods linked as external stubs should be excluded if they are detected
        val (externalMs, internalMs) = tgtMs.partition(_.isExternal)
        (if (externalMs.nonEmpty && internalMs.nonEmpty) internalMs else tgtMs)
          .foreach { tgtM =>
            if (!callsOut.contains(tgtM.fullName)) {
              dstGraph.addEdge(call, tgtM, EdgeTypes.CALL)
            } else {
              fallbackToStaticResolution(call, dstGraph)
            }
          }
      case None =>
        fallbackToStaticResolution(call, dstGraph)
    }
  }

  /** In the case where the method isn't an internal method and cannot be resolved by crawling TYPE_DECL nodes it can be
    * resolved from the map of external methods.
    */
  private def fallbackToStaticResolution(call: Call, dstGraph: DiffGraphBuilder): Unit = {
    methodMap.get(call.methodFullName) match {
      case Some(tgtM) => dstGraph.addEdge(call, tgtM, EdgeTypes.CALL)
      case None       => printLinkingError(call)
    }
  }

  private def nodesWithFullName(x: String): Iterator[StoredNode] =
    cpg.graph.nodesWithProperty(PropertyNames.FullName, x).cast[StoredNode]

  private def methodFullNameToNode(x: String): Option[Method] =
    nodesWithFullName(x).collectFirst { case x: Method => x }

  @inline
  private def printLinkingError(call: Call): Unit = {
    logger.info(
      s"Unable to link dynamic CALL with METHOD_FULL_NAME ${call.methodFullName} and context: " +
        s"${call.code} @ line ${call.lineNumber}"
    )
  }
}

object DynamicCallLinker {
  private val logger: Logger = LoggerFactory.getLogger(classOf[DynamicCallLinker])

  /** A class's subobjects for one method: per class, the roots of its subobjects, each with the topmost definer of the
    * method on the way down from that root; and per root, the final overriders among the subobjects that contain it.
    */
  private case class Subobjects(
    ofClass: mutable.LinkedHashMap[String, mutable.LinkedHashSet[(String, Option[String])]],
    overridersAbove: String => List[String]
  )
}
