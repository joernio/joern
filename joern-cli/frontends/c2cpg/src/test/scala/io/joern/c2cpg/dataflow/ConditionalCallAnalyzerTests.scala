package io.joern.c2cpg.dataflow

import io.joern.c2cpg.testfixtures.DataFlowCodeToCpgSuite
import io.joern.dataflowengineoss.language.*
import io.joern.dataflowengineoss.queryengine.condition.CallRule
import io.shiftleft.codepropertygraph.generated.nodes.Call
import io.shiftleft.semanticcpg.language.*

class ConditionalCallAnalyzerTests extends DataFlowCodeToCpgSuite {

  "OpenBSD M_WAITOK during suspend" should {
    val cpg = code("""
        |#define M_WAITOK 1
        |#define DVACT_SUSPEND 2
        |void panic();
        |void* malloc(int size, int type, int flags);
        |
        |void test_activate(int action) {
        |    if (action == DVACT_SUSPEND) {
        |        malloc(1024, 0, M_WAITOK); // target bad call
        |    } else {
        |        panic();                   // hard stop
        |        malloc(128, 0, M_WAITOK);  // unreachable
        |    }
        |}
        |""".stripMargin)

    val method       = cpg.method("test_activate").head
    val action       = method.parameter.name("action").head
    val mallocWaitOk = CallRule("malloc", argument = Some((3, BigInt(1))), expanded = true)
    val panic        = CallRule("panic")
    val targetCalls  = Vector(mallocWaitOk)
    val hardStops    = Vector(panic)

    "find the sleeping malloc when action is DVACT_SUSPEND" in {
      val results =
        method.conditionallyReachesCalls(Map(action -> BigInt(2)), targetCalls, hardStops).l
      results.size shouldBe 1
      val result = results.head
      result.root shouldBe method
      result.target.name shouldBe "malloc"
      result.target.code shouldBe "malloc(1024, 0, M_WAITOK)"
    }

    "find no sleeping malloc when action is not DVACT_SUSPEND (pruned at panic)" in {
      val results =
        method.conditionallyReachesCalls(Map(action -> BigInt(0)), targetCalls, hardStops).l
      results shouldBe empty
    }
  }

  "switch on seeded action" should {
    val cpg = code("""
        |#define DVACT_RESUME 4
        |#define M_WAITOK 1
        |void panic();
        |void sink(void);
        |void* malloc(int size, int type, int flags);
        |
        |void test_switch(int act) {
        |  switch (act) {
        |  case DVACT_RESUME:
        |    sink();
        |    break;
        |  default:
        |    panic();
        |    break;
        |  }
        |}
        |""".stripMargin)

    val method = cpg.method("test_switch").head
    val act    = method.parameter.name("act").head
    val panic  = CallRule("panic")

    "reach sink when act matches resume case" in {
      val results = method
        .conditionallyReachesCalls(Map(act -> BigInt(4)), Vector(CallRule("sink")), Vector(panic))
        .l
      results.size shouldBe 1
      results.head.target.name shouldBe "sink"
    }

    "not reach sink when act misses resume case and panic prunes default" in {
      val results = method
        .conditionallyReachesCalls(Map(act -> BigInt(0)), Vector(CallRule("sink")), Vector(panic))
        .l
      results shouldBe empty
    }
  }

  "interprocedural dwxe-style activate" should {
    val cpg = code("""
        |#define M_WAITOK 1
        |#define M_TEMP 127
        |#define DVACT_RESUME 4
        |void panic();
        |void* malloc(int size, int type, int flags);
        |
        |void dwxe_init(int sc) {
        |  int len = 16;
        |  malloc(len, M_TEMP, M_WAITOK);
        |}
        |
        |void dwxe_activate(int act) {
        |  switch (act) {
        |  case DVACT_RESUME:
        |    dwxe_init(0);
        |    break;
        |  default:
        |    panic();
        |    break;
        |  }
        |}
        |
        |void recurse_helper(int n) {
        |  if (n > 0) {
        |    recurse_helper(n);
        |  }
        |}
        |""".stripMargin)

    val activate     = cpg.method("dwxe_activate").head
    val act          = activate.parameter.name("act").head
    val mallocWaitOk = CallRule("malloc", argument = Some((3, BigInt(1))), expanded = true)
    val panic        = CallRule("panic")

    "find malloc in callee with call chain on path when act is DVACT_RESUME" in {
      val results =
        activate.conditionallyReachesCalls(Map(act -> BigInt(4)), Vector(mallocWaitOk), Vector(panic)).l
      results.size shouldBe 1
      val result = results.head
      result.root shouldBe activate
      result.target.name shouldBe "malloc"
      val callNames = result.path.collect { case call: Call => call.name }
      callNames.filter(name => name == "dwxe_init" || name == "malloc") shouldBe List("dwxe_init", "malloc")
    }

    "find no malloc when act does not enter resume case" in {
      val results =
        activate.conditionallyReachesCalls(Map(act -> BigInt(0)), Vector(mallocWaitOk), Vector(panic)).l
      results shouldBe empty
    }

    "terminate on direct self-recursion without re-entering the same callee" in {
      val helper  = cpg.method("recurse_helper").head
      val nParam  = helper.parameter.name("n").head
      val results =
        helper.conditionallyReachesCalls(Map(nParam -> BigInt(1)), Vector(CallRule("recurse_helper")), Vector.empty).l
      results.size shouldBe 1
      results.head.target.name shouldBe "recurse_helper"
    }
  }

}
