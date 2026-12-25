package io.joern.c2cpg.dataflow

import io.joern.c2cpg.parser.FileDefaults
import io.joern.c2cpg.testfixtures.DataFlowCodeToCpgSuite
import io.joern.dataflowengineoss.language.*
import io.shiftleft.semanticcpg.language.*

class SehStatementDataflowTests extends DataFlowCodeToCpgSuite {

  for (extension <- List(FileDefaults.CExt, FileDefaults.CppExt)) {
    s"Structured exception handling in a $extension file" should {

      "pass taint through the body and the handler" in {
        val cpg = code(
          """void sink(int value) {}
            |void test(int first, int second) {
            |  int value = 0;
            |  __try {
            |    value = first;
            |  } __except (1) {
            |    value = second;
            |  }
            |  sink(value);
            |}
            |""".stripMargin,
          s"Test$extension"
        )
        def sink                         = cpg.call.name("sink").argument(1)
        def flowsFrom(parameter: String) =
          sink.reachableByFlows(cpg.method.name("test").parameter.name(parameter)).map(flowToResultPairs).l
        flowsFrom("first") shouldBe List(
          List(("test(int first, int second)", 2), ("value = first", 5), ("sink(value)", 9))
        )
        flowsFrom("second") shouldBe List(
          List(("test(int first, int second)", 2), ("value = second", 7), ("sink(value)", 9))
        )
      }
    }
  }
}
