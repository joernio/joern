package io.joern.javasrc2cpg.querying.dataflow

import io.joern.dataflowengineoss.language.*
import io.joern.javasrc2cpg.testfixtures.JavaSrcCode2CpgFixture
import io.shiftleft.semanticcpg.language.*

class GetterFieldTaintTests extends JavaSrcCode2CpgFixture(withOssDataflow = true) {

  private val testCode = """
      |public class BaseSafe {
      |    static class Box {
      |        String val;
      |        String safe = "constant";
      |        String getVal() { return val; }
      |        String getSafe() { return safe; }
      |    }
      |    void handle(javax.servlet.http.HttpServletRequest req) throws java.io.IOException {
      |        Box b = new Box();
      |        b.val = req.getParameter("cmd");
      |        Runtime.getRuntime().exec(b.getSafe());
      |    }
      |    void vulnerableHandle(javax.servlet.http.HttpServletRequest req) throws java.io.IOException {
      |        Box b = new Box();
      |        b.val = req.getParameter("cmd");
      |        Runtime.getRuntime().exec(b.getVal());
      |    }
      |    void twoFieldsHandle(javax.servlet.http.HttpServletRequest req) throws java.io.IOException {
      |        Box b = new Box();
      |        b.val = req.getParameter("cmd");
      |        b.safe = req.getParameter("cmd");
      |        Runtime.getRuntime().exec(b.getVal());
      |    }
      |}
      |""".stripMargin

  "Dataflow through getters" should {

    "not propagate a write to one field into a getter that reads another field" in {
      val cpg    = code(testCode)
      val source = cpg.method.nameExact("handle").call.name("getParameter")
      val sink   = cpg.method.nameExact("handle").call.name("exec").argument(1)
      sink.reachableByFlows(source).size shouldBe 0
    }

    "preserve a matching flow when another field has the same source" in {
      val cpg    = code(testCode)
      val source = cpg.method.nameExact("twoFieldsHandle").call.name("getParameter")
      val sink   = cpg.method.nameExact("twoFieldsHandle").call.name("exec").argument(1).l
      sink.reachableByFlows(source).l.size shouldBe 1
    }

    "propagate a write to a field into a getter that reads it" in {
      val cpg    = code(testCode)
      val source = cpg.method.nameExact("vulnerableHandle").call.name("getParameter")
      val sink   = cpg.method.nameExact("vulnerableHandle").call.name("exec").argument(1).l
      sink.reachableByFlows(source).map(flowToResultPairs).l shouldBe List(
        List(
          ("getParameter(\"cmd\")", Some(16)),
          ("b.val = req.getParameter(\"cmd\")", Some(16)),
          ("b.getVal()", Some(17)),
          ("getVal(this)", Some(6)),
          ("return val;", Some(6)),
          ("RET", Some(6)),
          ("b.getVal()", Some(17))
        )
      )
    }
  }
}
