package io.joern.x2cpg.frontendspecific.c2cpg

import io.joern.x2cpg.Defines.DynamicCallUnknownFullName
import io.shiftleft.codepropertygraph.generated.Cpg
import io.shiftleft.codepropertygraph.generated.DispatchTypes
import io.shiftleft.codepropertygraph.generated.EdgeTypes
import io.shiftleft.codepropertygraph.generated.Languages
import io.shiftleft.codepropertygraph.generated.ModifierTypes
import io.shiftleft.codepropertygraph.generated.PropertyNames
import io.shiftleft.codepropertygraph.generated.nodes.Call
import io.shiftleft.codepropertygraph.generated.nodes.Method
import io.shiftleft.codepropertygraph.generated.nodes.TypeDecl
import io.shiftleft.passes.CpgPass
import io.shiftleft.semanticcpg.language.*

import scala.collection.mutable

/** Sets the callees of each C++ virtual call through a class member, in place of the CALL edges that
  * `DynamicCallLinker` wrote for it. A call through a class `T` of a method `m` can run:
  *
  *   - where `T` defines `m`, that method and the methods that override it;
  *   - where `T` inherits `m`, for `T` and each class `X` that derives from it, the final overriders of the inherited
  *     `m` for each subobject of `T` in `X` ([class.virtual]/2). A virtual base, which c2cpg records with a
  *     [[Defines.VirtualBaseTag]] tag, is one subobject that all classes naming it share ([class.mi]/4), so the final
  *     overrider can be in a class that does not derive from `T`.
  *
  * Which methods a method overrides is what CDT finds in c2cpg, which records it with [[Defines.OverriddenMethodTag]]
  * tags on the method. Where CDT cannot find them, which c2cpg records with a [[Defines.OverridesUnknownTag]] tag, the
  * method overrides a superclass's method of the same name and signature, and the method a class binds under them (an
  * override of a member of a class template instance, whose own signature differs).
  *
  * Which `m` `T` inherits is the one name lookup finds, which CDT does in c2cpg and which accounts for
  * using-declarations and hiding. c2cpg records it with a [[Defines.CalledDeclarationTag]] tag on the call where it is
  * a member of another class than `T`. On each path up from `T`, the inherited `m` is the first method found that is
  * that member or overrides it. Where the call has no such tag, it is the first method of the call's name and signature
  * found.
  *
  * While a constructor or destructor runs, the dynamic type of its object is its class ([class.cdtor]/4). A call
  * through `this` there, which c2cpg tags with that class in a [[Defines.DynamicTypeTag]] tag, can run only the final
  * overriders in that class.
  *
  * A pure virtual method, which c2cpg marks ABSTRACT, is not among a call's callees where another method is.
  *
  * A class's methods are its AST children and the internal methods it binds whose full name places them in it (a member
  * defined out of line). The methods a call can run are worked out only for the classes and methods that calls reach.
  *
  * A call whose class holds no such method keeps the callees `DynamicCallLinker` gave it, and so do calls that are not
  * through a class member, such as calls through a function pointer. Methods of other calls lose the CALL edges that do
  * not lead to one of these callees, and duplicate CALL edges.
  */
class CppVirtualCallLinker(cpg: Cpg) extends CpgPass(cpg) {

  import CppVirtualCallLinker.*

  private val typeMap   = mutable.Map.empty[String, TypeDecl]
  private val methodMap = mutable.Map.empty[String, Method]
  // Per method full name, the full names of the methods CDT finds it overrides
  private val overridden = mutable.Map.empty[String, mutable.LinkedHashSet[String]]
  // Per method full name, the full names of the methods CDT finds override it
  private val overriders = mutable.Map.empty[String, mutable.LinkedHashSet[String]]
  // The full names of the methods whose overridden methods CDT cannot find
  private val overridesUnknown = mutable.Set.empty[String]
  private val ownMethodCache   = mutable.Map.empty[String, List[String]]
  private val subclassCache    = mutable.Map.empty[String, mutable.LinkedHashSet[String]]
  private val baseCache        = mutable.Map.empty[String, List[(String, Boolean)]]
  private val ancestorCache    = mutable.Map.empty[String, Set[String]]
  private val subobjectCache   = mutable.Map.empty[(String, Target), Subobjects]
  // Per call full name, the class of the declaration the call names and the object's dynamic type, the methods a call
  // can run
  private val calleeCache = mutable.Map.empty[(String, Option[String], Option[String]), Option[List[String]]]

  override def run(dstGraph: DiffGraphBuilder): Unit = {
    if (!cpg.metaData.language.exists(language => language == Languages.NEWC || language == Languages.C)) return
    val calls = cpg.call.filter(_.dispatchType == DispatchTypes.DYNAMIC_DISPATCH).l
    if (calls.isEmpty) return
    initMaps()
    calls.foreach(setCallees(_, dstGraph))
  }

  private def initMaps(): Unit = {
    cpg.typeDecl.foreach { typeDecl => typeMap.put(typeDecl.fullName, typeDecl) }
    cpg.method.filterNot(_.name.startsWith("<operator>")).foreach { method =>
      methodMap.put(method.fullName, method)
      method._tagViaTaggedByOut.foreach { tag =>
        tag.name match {
          case Defines.OverriddenMethodTag =>
            overridden.getOrElseUpdate(method.fullName, mutable.LinkedHashSet.empty).add(tag.value)
            overriders.getOrElseUpdate(tag.value, mutable.LinkedHashSet.empty).add(method.fullName)
          case Defines.OverridesUnknownTag => overridesUnknown.add(method.fullName)
          case _                           =>
        }
      }
    }
  }

  /** Returns the full names of the class's methods. */
  private def ownMethods(typeDeclFullName: String): List[String] =
    ownMethodCache.getOrElseUpdate(
      typeDeclFullName,
      typeMap.get(typeDeclFullName).toList.flatMap { typeDecl =>
        (typeDecl._methodViaAstOut ++ boundOwnMethods(typeDecl)).fullName.distinct
      }
    )

  /** Returns the methods the class binds that are its own but not its AST children: members defined out of line. An
    * inherited or external method that its vtable lists is not one, nor is a member of a nested class. A binding may
    * have no REF.
    */
  private def boundOwnMethods(typeDecl: TypeDecl): Iterator[Method] =
    typeDecl.bindsOut.flatMap(_.refOut).collectAll[Method].filter { bound =>
      !bound.isExternal && declaringTypeFullName(bound) == typeDecl.fullName && !bound._astIn.exists {
        case _: TypeDecl => true
        case _           => false
      }
    }

  /** Returns the full name of the class whose member the method is: the method's full name without its name and
    * signature.
    */
  private def declaringTypeFullName(method: Method): String =
    method.fullName.stripSuffix(s":${method.signature}").stripSuffix(s".${method.name}")

  private def setCallees(call: Call, dstGraph: DiffGraphBuilder): Unit = {
    if (call.methodFullName == "<empty>" || call.methodFullName == DynamicCallUnknownFullName) return
    callees(call).foreach { targets =>
      val methods                  = targets.flatMap(methodFullNameToNode).distinct
      val (externalMs, internalMs) = methods.partition(_.isExternal)
      val found                    = if (externalMs.nonEmpty && internalMs.nonEmpty) internalMs else methods
      val concrete                 = found.filterNot(_.modifier.modifierType.contains(ModifierTypes.ABSTRACT))
      val wanted                   = if (concrete.nonEmpty) concrete else found
      val linked                   = mutable.Set.empty[Method]
      call.outE(EdgeTypes.CALL).foreach { edge =>
        edge.dst match {
          case method: Method if wanted.contains(method) && linked.add(method) =>
          case _                                                               => dstGraph.removeEdge(edge)
        }
      }
      wanted.filterNot(linked.contains).foreach(dstGraph.addEdge(call, _, EdgeTypes.CALL))
    }
  }

  /** Returns the full names of the methods the call can run, or nothing where the call's class holds no method of the
    * call's name and signature.
    */
  private def callees(call: Call): Option[List[String]] = {
    if (!call.methodFullName.contains(":")) return None
    // the signature may hold a `:` of its own (a conditional in a template argument)
    val (fullName, signature) =
      if (call.signature.nonEmpty && call.methodFullName.endsWith(s":${call.signature}")) {
        (call.methodFullName.stripSuffix(s":${call.signature}"), call.signature)
      } else {
        val index = call.methodFullName.lastIndexOf(":")
        (call.methodFullName.take(index), call.methodFullName.drop(index + 1))
      }
    val typeDeclFullName = fullName.stripSuffix(s".${call.name}")
    val declaration      = call._tagViaTaggedByOut.nameExact(Defines.CalledDeclarationTag).value.headOption
    val declaringClass   = declaration.map(_.stripSuffix(s":$signature").stripSuffix(s".${call.name}"))
    val dynamicType      = call._tagViaTaggedByOut
      .nameExact(Defines.DynamicTypeTag)
      .value
      .headOption
      .filter(allSubclasses(typeDeclFullName).contains)
    calleeCache.getOrElseUpdate(
      (call.methodFullName, declaringClass, dynamicType), {
        val defined = ownMethods(typeDeclFullName).contains(call.methodFullName)
        val targets =
          if (defined && dynamicType.isEmpty) {
            // Every class that holds a subobject of a class that defines the method derives from it, so there a
            // virtual base adds no target.
            (call.methodFullName :: overridersOf(typeDeclFullName, call.methodFullName, call.name, signature)).distinct
          } else {
            val inherited =
              if (defined) List((call.methodFullName, None))
              else nearestInheritedMethods(typeDeclFullName, call.name, signature, declaration, declaringClass)
            val mostDerived = dynamicType.map(List(_)).getOrElse(allSubclasses(typeDeclFullName).toList)
            finalOverriders(typeDeclFullName, call.name, signature, inherited, mostDerived)
          }
        Option.when(targets.nonEmpty)(targets)
      }
    )
  }

  /** Returns whether the method is the given one or overrides it. */
  private def overrides(methodFullName: String, targetFullName: String): Boolean =
    methodFullName == targetFullName || overridden.get(methodFullName).exists(_.contains(targetFullName))

  /** Returns the full names of the methods that override the given one: the ones CDT finds, and the subclasses' methods
    * of its name and signature whose overridden methods CDT cannot find.
    */
  private def overridersOf(
    typeDeclFullName: String,
    methodFullName: String,
    name: String,
    signature: String
  ): List[String] = {
    val unresolved =
      if (overridesUnknown.isEmpty) Nil
      else allSubclasses(typeDeclFullName).toList.flatMap(staticLookup(_, name, signature)).filter(overridesUnknown)
    overriders.get(methodFullName).toList.flatten ++ unresolved
  }

  /** Returns the class's method that is the given one or overrides it, or where CDT cannot find what the class's
    * methods override, its method of the given name and signature.
    */
  private def overriderIn(typeDeclFullName: String, target: Target): Option[String] =
    ownMethods(typeDeclFullName)
      .find(overrides(_, target.fullName))
      .orElse(staticLookup(typeDeclFullName, target.name, target.signature).filter(overridesUnknown))

  /** Recursively returns all the sub-types of the given type declaration, the type itself first. Does account for
    * circular hierarchies.
    */
  private def allSubclasses(typeDeclFullName: String): mutable.LinkedHashSet[String] =
    subclassCache.getOrElseUpdate(
      typeDeclFullName,
      typeMap.get(typeDeclFullName) match {
        case Some(typeDecl) => subclassTraversal(typeDecl, mutable.LinkedHashSet.empty).map(_.fullName)
        case None           => mutable.LinkedHashSet.empty
      }
    )

  private def subclassTraversal(
    cur: TypeDecl,
    visitedNodes: mutable.LinkedHashSet[TypeDecl]
  ): mutable.LinkedHashSet[TypeDecl] = {
    if (visitedNodes.add(cur)) {
      cpg.typ
        .fullNameExact(cur.fullName)
        .inheritsFromIn
        .collectAll[TypeDecl]
        .foreach(subclassTraversal(_, visitedNodes))
    }
    visitedNodes
  }

  /** Returns the class's method of the given name and signature: its own, or the one it binds under them. */
  private def staticLookup(typeDeclFullName: String, name: String, signature: String): Option[String] =
    typeMap.get(typeDeclFullName).flatMap { typeDecl =>
      typeDecl._methodViaAstOut
        .nameExact(name)
        .signatureExact(signature)
        .fullName
        .headOption
        .orElse(
          typeDecl.bindsOut
            .filter(binding => binding.name == name && binding.signature == signature)
            .map(_.methodFullName)
            .find(methodMap.contains)
        )
    }

  /** Returns the class's direct bases, each with whether it is virtual. */
  private def bases(typeDeclFullName: String): List[(String, Boolean)] =
    baseCache.getOrElseUpdate(
      typeDeclFullName,
      typeMap.get(typeDeclFullName).toList.flatMap { typeDecl =>
        val virtualBases = typeDecl._tagViaTaggedByOut.nameExact(Defines.VirtualBaseTag).value.toSet
        typeDecl._typeViaInheritsFromOut.l.flatMap { base =>
          base.referencedTypeDecl.fullName.map(_ -> virtualBases.contains(base.fullName))
        }
      }
    )

  /** Returns the classes the class derives from, directly or not. */
  private def ancestors(typeDeclFullName: String): Set[String] =
    ancestorCache.getOrElseUpdate(
      typeDeclFullName, {
        val found = mutable.LinkedHashSet.empty[String]
        val todo  = mutable.Stack(typeDeclFullName)
        while (todo.nonEmpty) {
          bases(todo.pop()).foreach { case (base, _) => if (found.add(base)) todo.push(base) }
        }
        found.toSet
      }
    )

  /** Returns the methods of the given name and signature that the class inherits: on each path up the hierarchy, the
    * method of the first superclass that defines one. Where the declaration name lookup finds is given, that is the
    * first method that is the declaration or overrides it. A method that such a superclass overrides is not one. Where
    * the declaring class, the class of the declaration, is one of the class's superclasses, the paths go only through
    * the superclasses that are or derive from it. Each comes with the last virtual base on its path, if any.
    */
  private def nearestInheritedMethods(
    typeDeclFullName: String,
    name: String,
    signature: String,
    declaration: Option[String],
    declaringClass: Option[String]
  ): List[(String, Option[String])] = {
    val visited = mutable.Set[(String, Option[String], Option[String])]((typeDeclFullName, None, declaringClass))
    // `towards` is the declaring class until the path reaches it
    def lookup(
      fullName: String,
      virtualBase: Option[String],
      towards: Option[String]
    ): List[(String, Option[String])] = {
      val towardsDeclaring = bases(fullName).filter { case (superClass, _) =>
        towards.exists(target => target == superClass || ancestors(superClass).contains(target))
      }
      val (superClasses, superTowards) =
        if (towardsDeclaring.nonEmpty) (towardsDeclaring, towards) else (bases(fullName), None)
      superClasses.flatMap { case (superClass, isVirtual) =>
        val lastVirtualBase = if (isVirtual) Some(superClass) else virtualBase
        val stillTowards    = superTowards.filterNot(_ == superClass)
        if (!visited.add((superClass, lastVirtualBase, stillTowards))) Nil
        else {
          val found = declaration match {
            case Some(declared) => overriderIn(superClass, Target(declared, name, signature))
            case None           => staticLookup(superClass, name, signature)
          }
          found match {
            case Some(method) => List((method, lastVirtualBase))
            case None         => lookup(superClass, lastVirtualBase, stillTowards)
          }
        }
      }
    }
    lookup(typeDeclFullName, None, declaringClass).distinct
  }

  /** Returns the methods a call through the class may run of the given methods of the given name and signature, which
    * the class defines or inherits, each with the last virtual base on its path: in each of the given most-derived
    * classes, each the class or deriving from it, the final overriders of the method for each subobject of the class.
    */
  private def finalOverriders(
    typeDeclFullName: String,
    name: String,
    signature: String,
    inherited: List[(String, Option[String])],
    mostDerived: List[String]
  ): List[String] = {
    mostDerived.flatMap { derived =>
      inherited.flatMap { case (method, virtualBase) =>
        val layout = subobjects(derived, Target(method, name, signature))
        layout.ofClass.get(typeDeclFullName).toList.flatten.flatMap { case (root, definerAbove) =>
          // The method's subobject lies below the last virtual base on its path, or else below the root of the call's
          // class's subobject. With no final overrider above that root, it is the topmost definer on the way down to
          // the method.
          val overridersAbove = layout.overridersAbove(virtualBase.getOrElse(root))
          if (overridersAbove.nonEmpty) overridersAbove
          else if (virtualBase.isDefined) List(method)
          else List(definerAbove.getOrElse(method))
        }
      }
    }.distinct
  }

  /** Summarizes the subobjects of the class for the given method, whose definers are the methods that are it or
    * override it. A non-virtual base is a subobject of each subobject that names it, and a virtual base is one
    * subobject that all of them share. So each subobject lies below one root, the class itself or one of its virtual
    * bases, through non-virtual bases only. Two subobjects of a class with the same root and the same topmost definer
    * of the method on the way down from that root have the same final overriders, so the walk visits each such pair
    * once.
    */
  private def subobjects(mostDerived: String, target: Target): Subobjects =
    subobjectCache.getOrElseUpdate(
      (mostDerived, target), {
        val ofClass = mutable.LinkedHashMap.empty[String, mutable.LinkedHashSet[(String, Option[String])]]
        // per virtual base, the subobjects that name it, each by its root and topmost definer
        val namedBy = mutable.LinkedHashMap.empty[String, mutable.LinkedHashSet[(String, Option[String])]]
        val roots   = mutable.LinkedHashSet(mostDerived)
        def visit(root: String, fullName: String, definerAbove: Option[String]): Unit = {
          val definer = definerAbove.orElse(overriderIn(fullName, target))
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

  private def methodFullNameToNode(fullName: String): Option[Method] =
    cpg.graph.nodesWithProperty(PropertyNames.FullName, fullName).collectFirst { case method: Method => method }

}

object CppVirtualCallLinker {

  /** A method, by its full name, name and signature. */
  private case class Target(fullName: String, name: String, signature: String)

  /** A class's subobjects for one method: per class, the roots of its subobjects, each with the topmost definer of the
    * method on the way down from that root; and per root, the final overriders among the subobjects that contain it.
    */
  private case class Subobjects(
    ofClass: mutable.LinkedHashMap[String, mutable.LinkedHashSet[(String, Option[String])]],
    overridersAbove: String => List[String]
  )

}
