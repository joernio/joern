package io.joern.x2cpg.passes.controlflow.cfgcreation

import flatgraph.misc.TestUtils.*
import io.joern.x2cpg.passes.controlflow.cfgcreation.Cfg.*
import io.shiftleft.codepropertygraph.generated.Cpg
import io.shiftleft.codepropertygraph.generated.nodes.NewLiteral
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

class CfgConcatTests extends AnyWordSpec with Matchers {

  "Cfg.concat" should {
    "append the nonempty CFGs from left to right as ++ does" in {
      val cpg = Cpg.empty
      try {
        val List(a, b, c, d) = List("a", "b", "c", "d").map(code => cpg.graph.addNode(NewLiteral().code(code)))
        val first            = Cfg(
          entryNode = Some(a),
          edges = List(CfgEdge(a, b, AlwaysEdge)),
          fringe = List(a -> FalseEdge, b -> TrueEdge),
          labeledNodes = Map("target" -> a),
          breaks = List(b -> 2),
          continues = List(a -> 1),
          caseLabels = List(b),
          jumpsToLabel = List(b -> "target")
        )
        val second = Cfg(
          entryNode = Some(c),
          edges = List(CfgEdge(c, d, AlwaysEdge)),
          labeledNodes = Map("target" -> d),
          breaks = List(d -> 1),
          continues = List(c -> 2),
          caseLabels = List(c),
          jumpsToLabel = List(a -> "*")
        )
        val concatenated = Cfg.concat(List(Cfg.empty, first, Cfg.empty, second, Cfg.empty))
        concatenated shouldBe first ++ second
        concatenated.edges shouldBe List(
          CfgEdge(a, b, AlwaysEdge),
          CfgEdge(c, d, AlwaysEdge),
          CfgEdge(a, c, FalseEdge),
          CfgEdge(b, c, TrueEdge)
        )
        concatenated.labeledNodes("target") shouldBe d
        concatenated.jumpsToLabel shouldBe List(b -> "target", a -> "*")
        Cfg.concat(List(Cfg.empty, Cfg.empty)) shouldBe Cfg.empty
      } finally cpg.close()
    }
  }
}
