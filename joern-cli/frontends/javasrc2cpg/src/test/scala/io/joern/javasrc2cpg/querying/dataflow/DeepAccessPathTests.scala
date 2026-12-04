package io.joern.javasrc2cpg.querying.dataflow

import io.joern.dataflowengineoss.language.*
import io.joern.javasrc2cpg.testfixtures.JavaSrcCode2CpgFixture
import io.shiftleft.semanticcpg.language.*

class DeepAccessPathTests extends JavaSrcCode2CpgFixture(withOssDataflow = true) {

  "Dataflow through two-field access paths" should {

    "propagate into a getter chain across a call" in {
      val cpg = code("""
          |public class PathVuln {
          |    static class Box {
          |        Box inner; String val;
          |        Box getInner() { return inner; }
          |        String getVal() { return val; }
          |    }
          |    void handle(javax.servlet.http.HttpServletRequest req) throws java.io.IOException {
          |        Box b = new Box(); b.inner = new Box();
          |        b.inner.val = req.getParameter("cmd");
          |        Runtime.getRuntime().exec(b.getInner().getVal());
          |    }
          |}
          |""".stripMargin)

      val source = cpg.call.name("getParameter")
      val sink   = cpg.call.name("exec").argument(1)
      sink.reachableByFlows(source).map(flowToResultPairs).l shouldBe List(
        List(
          ("getParameter(\"cmd\")", Some(10)),
          ("b.inner.val = req.getParameter(\"cmd\")", Some(10)),
          ("b.getInner()", Some(11)),
          ("getInner(this)", Some(5)),
          ("return inner;", Some(5)),
          ("RET", Some(5)),
          ("b.getInner()", Some(11)),
          ("getVal(this)", Some(6)),
          ("return val;", Some(6)),
          ("RET", Some(6)),
          ("b.getInner().getVal()", Some(11))
        )
      )
    }

    "propagate out of a callee store into a field of a field" in {
      val cpg = code("""
          |public class ParamHeldVuln {
          |    static final class Cell { String v; }
          |    static final class Task { Cell c = new Cell(); }
          |    static void put(Task t, String s) { t.c.v = s; }
          |    void handle(javax.servlet.http.HttpServletRequest req) throws java.io.IOException {
          |        Task t = new Task();
          |        put(t, req.getParameter("cmd"));
          |        Runtime.getRuntime().exec(t.c.v);
          |    }
          |}
          |""".stripMargin)

      val source = cpg.call.name("getParameter")
      val sink   = cpg.call.name("exec").argument(1)
      sink.reachableByFlows(source).map(flowToResultPairs).l shouldBe List(
        List(
          ("getParameter(\"cmd\")", Some(8)),
          ("put(Task t, String s)", Some(5)),
          ("t.c.v = s", Some(5)),
          ("RET", Some(5)),
          ("put(t, req.getParameter(\"cmd\"))", Some(8)),
          ("Runtime.getRuntime().exec(t.c.v)", Some(9))
        )
      )
    }
  }
}
