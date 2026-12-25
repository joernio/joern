package io.joern.c2cpg.passes

import io.joern.x2cpg.frontendspecific.c2cpg.Defines.{OverriddenMethodTag, OverridesUnknownTag}
import io.shiftleft.codepropertygraph.generated.Cpg
import io.shiftleft.codepropertygraph.generated.EdgeTypes
import io.shiftleft.codepropertygraph.generated.nodes.{Method, NewTag}
import io.shiftleft.passes.CpgPass
import io.shiftleft.semanticcpg.language.*

import scala.collection.mutable

/** Tags the METHOD of each C++ member function with the member functions CDT finds it overrides, as the AST creation
  * passes recorded them by full name, or where CDT cannot find them, with [[OverridesUnknownTag]]. A member function
  * that CDT finds in one file and cannot in another has the ones it finds. It runs once every METHOD exists, the ones
  * of member functions that are only declared included. All methods with the same tag name and value share one tag.
  */
class OverriddenMethodsPass(cpg: Cpg, accumulator: AstCreationPass.Accumulator) extends CpgPass(cpg) {

  override def run(dstGraph: DiffGraphBuilder): Unit = {
    val overridden = accumulator.overriddenMethods
    val unknown    = accumulator.overridesUnknown.filterNot(overridden.contains)
    if (overridden.isEmpty && unknown.isEmpty) return
    val tags                                                   = mutable.HashMap.empty[(String, String), NewTag]
    def tag(method: Method, name: String, value: String): Unit = {
      val node = tags.getOrElseUpdate(
        (name, value), {
          val newTag = NewTag().name(name).value(value)
          dstGraph.addNode(newTag)
          newTag
        }
      )
      dstGraph.addEdge(method, node, EdgeTypes.TAGGED_BY)
    }
    cpg.method.foreach { method =>
      overridden.get(method.fullName).foreach(_.foreach(tag(method, OverriddenMethodTag, _)))
      if (unknown.contains(method.fullName)) tag(method, OverridesUnknownTag, "")
    }
  }

}
