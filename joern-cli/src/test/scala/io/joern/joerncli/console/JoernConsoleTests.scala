package io.joern.joerncli.console

import io.joern.dataflowengineoss.layers.dataflows.OssDataFlowOptions
import io.joern.dataflowengineoss.semanticsloader.{FlowSemantic, Semantics}
import io.shiftleft.codepropertygraph.generated.nodes.Method
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

class JoernConsoleTests extends AnyWordSpec with Matchers {

  "the data-flow layer of the console" should {

    "use the Semantics of `ossDataFlowOptions`" in {
      val custom: Semantics = new Semantics {
        override def forMethod(method: Method): Option[FlowSemantic] = None
      }
      val console = new JoernConsole
      console.ossDataFlowOptions = new OssDataFlowOptions(semantics = custom)

      console.dataFlowLayer().semantics shouldBe theSameInstanceAs(custom)
    }
  }
}
