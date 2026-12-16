package io.joern.dataflowengineoss.passes.reachingdef

import io.shiftleft.codepropertygraph.generated.EdgeTypes
import io.shiftleft.codepropertygraph.generated.nodes.{
  NewMethod,
  NewMethodParameterIn,
  NewMethodParameterOut,
  NewMethodReturn
}
import io.shiftleft.semanticcpg.language.*
import io.shiftleft.semanticcpg.testing.MockCpg
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

class ReachingDefFlowGraphTests extends AnyWordSpec with Matchers {

  "ReachingDefFlowGraph of a method with two parameters of the same index" should {

    /** Parameters of index 1, 2, 2 and 3, in this order; the first of index 2 has no output parameter. */
    val cpg = MockCpg().withCustom { (diffGraph, _) =>
      val method       = NewMethod().name("f").fullName("f")
      val methodReturn = NewMethodReturn().order(5)
      diffGraph.addNode(method)
      diffGraph.addNode(methodReturn)
      diffGraph.addEdge(method, methodReturn, EdgeTypes.AST)
      List(1, 2, 2, 3).zipWithIndex.foreach { case (index, position) =>
        val parameter = NewMethodParameterIn().name(s"p$position").index(index).order(position + 1)
        diffGraph.addNode(parameter)
        diffGraph.addEdge(method, parameter, EdgeTypes.AST)
        if (position != 1) {
          val output = NewMethodParameterOut().name(s"p$position").index(index).order(position + 1)
          diffGraph.addNode(output)
          diffGraph.addEdge(parameter, output, EdgeTypes.PARAMETER_LINK)
          diffGraph.addEdge(method, output, EdgeTypes.AST)
        }
      }
    }.cpg

    "link the neighbours of index 2 to its first parameter and to its first output parameter" in {
      val method                           = cpg.method.nameExact("f").head
      val List(first, second, third, last) = method.parameter.sortBy(_.order).l
      val flowGraph                        = new ReachingDefFlowGraph(method)
      flowGraph.succ(first) shouldBe List(second)
      flowGraph.pred(last) shouldBe List(second)
      flowGraph.succ(first.asOutput.head) shouldBe List(third.asOutput.head)
      flowGraph.pred(last.asOutput.head) shouldBe List(third.asOutput.head)
    }
  }
}
