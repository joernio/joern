package io.joern.c2cpg.dataflow

import io.joern.c2cpg.testfixtures.DataFlowCodeToCpgSuite
import io.joern.dataflowengineoss.language.*
import io.joern.dataflowengineoss.queryengine.condition.{CallRule, ConditionalCallAnalyzer}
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

  "multi-file OpenBSD sili_pci_activate wrapper chain" should {
    val cpg = code(
      """
        |#include "sili.h"
        |int config_activate_children(struct device *, int);
        |
        |int sili_pci_activate(struct device *self, int act) {
        |  struct sili_softc *sc = (struct sili_softc *)self;
        |  int rv = 0;
        |
        |  switch (act) {
        |  case DVACT_RESUME:
        |    sili_resume(sc);
        |    rv = config_activate_children(self, act);
        |    break;
        |  default:
        |    rv = config_activate_children(self, act);
        |    break;
        |  }
        |  return (rv);
        |}
        |""".stripMargin,
      "sili_pci.c"
    ).moreCode(
      """
        |#include "sili.h"
        |
        |int sili_ccb_alloc(struct sili_port *sp) {
        |  sp->sp_ccbs = mallocarray(32, sizeof(int), M_DEVBUF, M_WAITOK);
        |  return 0;
        |}
        |
        |int sili_ata_probe(void *xsc, int port, int lun) {
        |  struct sili_softc *sc = xsc;
        |  struct sili_port *sp = &sc->sc_ports[port];
        |  if (lun != 0) {
        |    return 0;
        |  }
        |  if (sili_ccb_alloc(sp) != 0)
        |    return 0;
        |  return 1;
        |}
        |
        |void sili_resume(struct sili_softc *sc) {
        |  int i;
        |  for (i = 0; i < sc->sc_nports; i++) {
        |    sili_ata_probe(sc, i, 0);
        |  }
        |}
        |""".stripMargin,
      "sili.c"
    ).moreCode(
      """
        |#include "sili.h"
        |
        |void *mallocarray(unsigned long nmemb, unsigned long size, int type, int flags) {
        |  if (flags & M_NOWAIT) {
        |    return malloc(size * nmemb, type, flags & ~M_WAITOK);
        |  }
        |  return malloc(size * nmemb, type, flags | M_ZERO);
        |}
        |""".stripMargin,
      "kern_malloc.c"
    ).moreCode(
      """
        |#define M_WAITOK 0x0001
        |#define M_NOWAIT 0x0002
        |#define M_ZERO   0x0008
        |#define M_DEVBUF 2
        |#define DVACT_SUSPEND 2
        |#define DVACT_RESUME  3
        |
        |struct device { int dv_unit; };
        |struct sili_port { void *sp_ccbs; };
        |struct sili_softc {
        |  int sc_nports;
        |  struct sili_port sc_ports[4];
        |};
        |
        |void panic(const char *);
        |void *malloc(unsigned long size, int type, int flags);
        |void *mallocarray(unsigned long nmemb, unsigned long size, int type, int flags);
        |void sili_resume(struct sili_softc *sc);
        |int sili_ata_probe(void *xsc, int port, int lun);
        |int sili_ccb_alloc(struct sili_port *sp);
        |""".stripMargin,
      "sili.h"
    )

    val activate = cpg.method.nameExact("sili_pci_activate").filterNot(_.isExternal).head
    val act      = activate.parameter.index(2).head
    val targets  =
      Vector(CallRule("malloc", argument = Some(3 -> BigInt(0x0001)), mask = Some(BigInt(0x0001)), expanded = true))
    val hardStops = Vector(CallRule("panic"))

    "reach malloc across translation units and mallocarray wrapper on DVACT_RESUME" in {
      val results =
        activate.conditionallyReachesCalls(Map(act -> BigInt(3)), targets, hardStops).l
      results.size shouldBe 1
      val result = results.head
      result.root shouldBe activate
      result.target.name shouldBe "malloc"
      result.target.code shouldBe "malloc(size * nmemb, type, flags | M_ZERO)"
      val chain = result.path.collect {
        case call: Call
            if Set("sili_resume", "sili_ata_probe", "sili_ccb_alloc", "mallocarray", "malloc").contains(call.name) =>
          call.name
      }
      chain shouldBe List("sili_resume", "sili_ata_probe", "sili_ccb_alloc", "mallocarray", "malloc")
    }

    "prune the resume chain when act is DVACT_SUSPEND" in {
      val results =
        activate.conditionallyReachesCalls(Map(act -> BigInt(2)), targets, hardStops).l
      results shouldBe empty
    }

    "prune sleeping malloc when mallocarray is called with M_NOWAIT" in {
      val allocMethod = cpg.method.nameExact("mallocarray").filterNot(_.isExternal).head
      val flagsParam  = allocMethod.parameter.nameExact("flags").head
      val results     =
        allocMethod.conditionallyReachesCalls(Map(flagsParam -> BigInt(0x0002)), targets, hardStops).l
      results shouldBe empty
    }
  }

  "helper dead-end and enum/local constant propagation" should {
    val cpg = code("""
        |#define M_WAITOK 1
        |enum dvact { DVACT_SUSPEND = 2, DVACT_RESUME = 3 };
        |void panic(void);
        |void* malloc(int size, int type, int flags);
        |
        |void fatal_wrapper(int cond) {
        |  if (cond == DVACT_SUSPEND) {
        |    panic();
        |  }
        |}
        |
        |void driver_activate(int act) {
        |  int local_act = act;
        |  fatal_wrapper(local_act);
        |  malloc(64, 0, M_WAITOK);
        |}
        |""".stripMargin)

    val method       = cpg.method.nameExact("driver_activate").head
    val actParam     = method.parameter.nameExact("act").head
    val mallocWaitOk = CallRule("malloc", argument = Some((3, BigInt(1))), expanded = true)
    val panicRule    = CallRule("panic")

    "stop caller continuation when callee hits hardStop on every path" in {
      val results =
        method.conditionallyReachesCalls(Map(actParam -> BigInt(2)), Vector(mallocWaitOk), Vector(panicRule)).l
      results shouldBe empty
    }

    "continue caller after callee when callee returns normally" in {
      val results =
        method.conditionallyReachesCalls(Map(actParam -> BigInt(3)), Vector(mallocWaitOk), Vector(panicRule)).l
      results.size shouldBe 1
      results.head.target.code shouldBe "malloc(64, 0, M_WAITOK)"
    }
  }

  "loop exit reaches the caller" should {
    val cpg = code("""
        |void bad_call(void);
        |
        |static void delay(unsigned int count) {
        |  if (count == 0)
        |    return;
        |  while (count != 0)
        |    --count;
        |}
        |
        |void example(void) {
        |  delay(1);
        |  bad_call();
        |}
        |
        |static void delay_ret(unsigned int count) {
        |  if (count == 0)
        |    return;
        |  while (count != 0)
        |    --count;
        |  return;
        |}
        |
        |void example_ret(void) {
        |  delay_ret(1);
        |  bad_call();
        |}
        |""".stripMargin)

    "reach bad_call after a while that falls through to the method exit" in {
      val example = cpg.method.nameExact("example").head
      val results =
        example.conditionallyReachesCalls(Map.empty, Vector(CallRule("bad_call")), Vector.empty).l
      results.size shouldBe 1
      results.head.target.name shouldBe "bad_call"
    }

    "reach bad_call after a while followed by an explicit return" in {
      val example = cpg.method.nameExact("example_ret").head
      val results =
        example.conditionallyReachesCalls(Map.empty, Vector(CallRule("bad_call")), Vector.empty).l
      results.size shouldBe 1
      results.head.target.name shouldBe "bad_call"
    }
  }

  "constant loop bounds" should {
    val cpg = code("""
        |void bad_call(void);
        |void later(void);
        |
        |void while_zero(void) {
        |  while (0)
        |    bad_call();
        |  later();
        |}
        |
        |void while_one(void) {
        |  while (1) {
        |  }
        |  later();
        |}
        |
        |#define RUN_ONCE() do { bad_call(); } while (0)
        |void macro_once(void) {
        |  RUN_ONCE();
        |  later();
        |}
        |
        |void do_while_zero(void) {
        |  do {
        |    bad_call();
        |  } while (0);
        |  later();
        |}
        |""".stripMargin)

    val targets = Vector(CallRule("bad_call"), CallRule("later"))

    "skip the body of while(0) and still reach the following call" in {
      val method  = cpg.method.nameExact("while_zero").head
      val results = method.conditionallyReachesCalls(Map.empty, targets, Vector.empty).l
      results.map(_.target.name) shouldBe List("later")
    }

    "not leave while(1) when the condition cannot change" in {
      val method  = cpg.method.nameExact("while_one").head
      val results = method.conditionallyReachesCalls(Map.empty, targets, Vector.empty).l
      results shouldBe empty
    }

    "run a do-while(0) body once and then the following call" in {
      val method  = cpg.method.nameExact("do_while_zero").head
      val results = method.conditionallyReachesCalls(Map.empty, targets, Vector.empty).l
      results.map(_.target.name).sorted shouldBe List("bad_call", "later")
    }

    "run an inlined do-while(0) macro once and then the following call" in {
      val method  = cpg.method.nameExact("macro_once").head
      val results = method.conditionallyReachesCalls(Map.empty, targets, Vector.empty).l
      results.map(_.target.name).sorted shouldBe List("bad_call", "later")
    }
  }

  "guards before parameter mutation" should {
    val cpg = code("""
        |void panic(void);
        |void bad_call(void);
        |
        |void guard_then_mutate(int count) {
        |  if (count == 0)
        |    panic();
        |  while (count != 0)
        |    --count;
        |  bad_call();
        |}
        |
        |void guard_then_assign(int act) {
        |  if (act == 3) {
        |    act = 0;
        |    bad_call();
        |  }
        |}
        |""".stripMargin)

    val panicRule = CallRule("panic")

    "stop at panic when the parameter is zero before the loop mutates it" in {
      val method  = cpg.method.nameExact("guard_then_mutate").head
      val param   = method.parameter.nameExact("count").head
      val results =
        method
          .conditionallyReachesCalls(Map(param -> BigInt(0)), Vector(CallRule("bad_call")), Vector(panicRule))
          .l
      results shouldBe empty
    }

    "reach bad_call when the parameter enters the loop and is then cleared" in {
      val method  = cpg.method.nameExact("guard_then_mutate").head
      val param   = method.parameter.nameExact("count").head
      val results =
        method
          .conditionallyReachesCalls(Map(param -> BigInt(1)), Vector(CallRule("bad_call")), Vector(panicRule))
          .l
      results.size shouldBe 1
      results.head.target.name shouldBe "bad_call"
    }

    "keep the guard value on the path that writes the parameter later" in {
      val method  = cpg.method.nameExact("guard_then_assign").head
      val param   = method.parameter.nameExact("act").head
      val results =
        method.conditionallyReachesCalls(Map(param -> BigInt(3)), Vector(CallRule("bad_call")), Vector.empty).l
      results.size shouldBe 1
      results.head.target.name shouldBe "bad_call"
    }
  }

  "walker scalability and loop soundness" should {
    val loopCpg = code("""
        |void bad_call(void);
        |
        |void for_empty_body(void) {
        |  int idx;
        |  for (idx = 10; idx > 0; idx--);
        |  bad_call();
        |}
        |
        |static void drain(unsigned long count) {
        |  while (count != 0)
        |    count = count - 1;
        |}
        |
        |void after_self_assign_loop(void) {
        |  drain(100000);
        |  bad_call();
        |}
        |""".stripMargin)

    val target = Vector(CallRule("bad_call"))

    "reach bad_call after an empty for with only a decrement update" in {
      val method  = loopCpg.method.nameExact("for_empty_body").head
      val results = method.conditionallyReachesCalls(Map.empty, target, Vector.empty).l
      results.size shouldBe 1
      results.head.target.name shouldBe "bad_call"
    }

    "reach bad_call after a self-referencing assignment loop without exhausting the step cap" in {
      val method  = loopCpg.method.nameExact("after_self_assign_loop").head
      val results = method.conditionallyReachesCalls(Map.empty, target, Vector.empty).l
      results.size shouldBe 1
      results.head.target.name shouldBe "bad_call"
    }

    val diamondIfLines = (1 to 16).map(_ => "  if (cond) { }").mkString("\n")
    val diamondCpg     = code(s"""
        |void bad_call(void);
        |void diamond_chain(int cond) {
        |$diamondIfLines
        |  bad_call();
        |}
        |""".stripMargin)

    "reach bad_call through sixteen unknown if diamonds without exponential steps" in {
      val method  = diamondCpg.method.nameExact("diamond_chain").head
      val results = method.conditionallyReachesCalls(Map.empty, target, Vector.empty).l
      results.size shouldBe 1
      results.head.target.name shouldBe "bad_call"
    }
  }

  "per-node join and fixedGlobals" should {
    val assignLines = (0 until 20).map(idx => s"  if (cond) { local$idx = $idx; }").mkString("\n")
    val assignCpg   = code(s"""
        |void bad_call(void);
        |void twenty_distinct_locals(int cond) {
        |$assignLines
        |  bad_call();
        |}
        |""".stripMargin)

    "finish twenty distinct-local diamonds in fewer than two hundred CFG steps" in {
      val method   = assignCpg.method.nameExact("twenty_distinct_locals").head
      val analyzer = new ConditionalCallAnalyzer(Vector(CallRule("bad_call")), Vector.empty)
      val results  = analyzer.analyze(method)
      analyzer.lastWalkSteps should be < 200
      results.size shouldBe 1
      results.head.target.name shouldBe "bad_call"
    }

    val coldCpg = code("""
        |void panic(void);
        |void bad_call(void);
        |
        |void check_cold(void) {
        |  extern int cold;
        |  if (cold)
        |    panic();
        |  bad_call();
        |}
        |
        |void helper(int cold) {
        |  if (cold)
        |    panic();
        |  bad_call();
        |}
        |
        |void call_helper(int runtime_cold) {
        |  helper(runtime_cold);
        |}
        |""".stripMargin)

    val target    = Vector(CallRule("bad_call"))
    val panicRule = Vector(CallRule("panic"))

    "prune bad_call when fixed cold is non-zero in a callee check" in {
      val method =
        coldCpg.method.nameExact("check_cold").head
      val analyzer =
        new ConditionalCallAnalyzer(target, panicRule, fixedGlobals = Map("cold" -> BigInt(2)))
      analyzer.analyze(method) shouldBe empty
    }

    "reach bad_call when fixed cold is zero in a callee check" in {
      val method =
        coldCpg.method.nameExact("check_cold").head
      val analyzer =
        new ConditionalCallAnalyzer(target, panicRule, fixedGlobals = Map("cold" -> BigInt(0)))
      val results = analyzer.analyze(method)
      results.size shouldBe 1
      results.head.target.name shouldBe "bad_call"
    }

    "not apply fixedGlobals to a shadowing parameter name" in {
      val caller   = coldCpg.method.nameExact("call_helper").head
      val runtime  = caller.parameter.nameExact("runtime_cold").head
      val analyzer =
        new ConditionalCallAnalyzer(target, panicRule, fixedGlobals = Map("cold" -> BigInt(2)))
      val results =
        analyzer.analyze(caller, Map(runtime -> BigInt(0)))
      results.size shouldBe 1
      results.head.target.name shouldBe "bad_call"
    }

    "reuse one analyzer instance across repeated analyze calls" in {
      val method =
        coldCpg.method.nameExact("check_cold").head
      val analyzer =
        new ConditionalCallAnalyzer(target, panicRule, fixedGlobals = Map("cold" -> BigInt(0)))
      val first           = analyzer.analyze(method)
      val stepsAfterFirst = analyzer.lastWalkSteps
      val second          = analyzer.analyze(method)
      first shouldBe second
      analyzer.lastWalkSteps shouldBe 0
      stepsAfterFirst should be > 0
    }
  }

  "file-scope cold and compositional outcome cache" should {
    val kirillCpg = code("""
        |#define DVACT_RESUME 4
        |#define M_WAITOK 1
        |
        |extern int cold;
        |void *malloc(unsigned long, int, int);
        |
        |void shared_wait(int flags) {
        |  if (cold == 2)
        |    malloc(16, 0, flags);
        |}
        |
        |int first_activate(void *self, int act) {
        |  if (act == DVACT_RESUME)
        |    shared_wait(M_WAITOK);
        |  return 0;
        |}
        |
        |int second_activate(void *self, int act) {
        |  if (act == DVACT_RESUME)
        |    shared_wait(M_WAITOK);
        |  return 0;
        |}
        |""".stripMargin)

    val mallocTargets =
      Vector(CallRule("malloc", argument = Some(3 -> BigInt(1)), mask = Some(BigInt(1)), expanded = true))
    val firstMethod  = kirillCpg.method.nameExact("first_activate").isNotStub.head
    val secondMethod = kirillCpg.method.nameExact("second_activate").isNotStub.head
    val firstArgs    = Map(firstMethod.parameter.index(2).head -> BigInt(4))
    val secondArgs   = Map(secondMethod.parameter.index(2).head -> BigInt(4))

    "prune malloc when fixed cold is zero" in {
      val analyzer = new ConditionalCallAnalyzer(mallocTargets, Vector.empty, fixedGlobals = Map("cold" -> BigInt(0)))
      analyzer.analyze(firstMethod, firstArgs).size shouldBe 0
    }

    "attribute reused analyzer hits to the second entry method and call site" in {
      val analyzer = new ConditionalCallAnalyzer(mallocTargets, Vector.empty, fixedGlobals = Map("cold" -> BigInt(2)))
      analyzer.analyze(firstMethod, firstArgs)
      val results = analyzer.analyze(secondMethod, secondArgs)
      results.map(_.root.name) shouldBe Vector("second_activate")
      results.head.path.head.method.name shouldBe "second_activate"
      val secondCallSiteLine =
        secondMethod.call.nameExact("shared_wait").head.lineNumber
      results.head.path.head.lineNumber shouldBe secondCallSiteLine
    }
  }

  "fixedGlobals versus global definitions and locals" should {
    val definedGlobalCpg = code("""
        |int cold = 1;
        |void bad_call(void);
        |void use_defined_global(void) {
        |  if (cold == 2)
        |    bad_call();
        |}
        |""".stripMargin)

    val undeclaredGlobalCpg = code("""
        |void bad_call(void);
        |void use_undeclared_global(void) {
        |  if (cold == 2)
        |    bad_call();
        |}
        |""".stripMargin)

    val localShadowCpg = code("""
        |int unknown_val(void);
        |void bad_call(void);
        |void block_local_cold(void) {
        |  int cold = unknown_val();
        |  if (cold == 2)
        |    bad_call();
        |}
        |
        |typedef int flag_t;
        |void typedef_local_cold(void) {
        |  flag_t cold = unknown_val();
        |  if (cold == 2)
        |    bad_call();
        |}
        |""".stripMargin)

    val badCallTarget = Vector(CallRule("bad_call"))

    "honor fixedGlobals over a file-scope definition" in {
      val method     = definedGlobalCpg.method.nameExact("use_defined_global").head
      val zeroCold   = new ConditionalCallAnalyzer(badCallTarget, Vector.empty, fixedGlobals = Map("cold" -> BigInt(0)))
      val pinnedCold = new ConditionalCallAnalyzer(badCallTarget, Vector.empty, fixedGlobals = Map("cold" -> BigInt(2)))
      zeroCold.analyze(method) shouldBe empty
      pinnedCold.analyze(method).map(_.target.name) shouldBe Vector("bad_call")
    }

    "honor fixedGlobals over an undeclared global identifier" in {
      val method     = undeclaredGlobalCpg.method.nameExact("use_undeclared_global").head
      val zeroCold   = new ConditionalCallAnalyzer(badCallTarget, Vector.empty, fixedGlobals = Map("cold" -> BigInt(0)))
      val pinnedCold = new ConditionalCallAnalyzer(badCallTarget, Vector.empty, fixedGlobals = Map("cold" -> BigInt(2)))
      zeroCold.analyze(method) shouldBe empty
      pinnedCold.analyze(method).map(_.target.name) shouldBe Vector("bad_call")
    }

    "let a block-scope int cold shadow fixedGlobals" in {
      val method =
        localShadowCpg.method.nameExact("block_local_cold").head
      val analyzer =
        new ConditionalCallAnalyzer(badCallTarget, Vector.empty, fixedGlobals = Map("cold" -> BigInt(0)))
      analyzer.analyze(method).map(_.target.name) shouldBe Vector("bad_call")
    }

    "let a typedef local cold shadow fixedGlobals" in {
      val method =
        localShadowCpg.method.nameExact("typedef_local_cold").head
      val analyzer =
        new ConditionalCallAnalyzer(badCallTarget, Vector.empty, fixedGlobals = Map("cold" -> BigInt(0)))
      analyzer.analyze(method).map(_.target.name) shouldBe Vector("bad_call")
    }
  }

}
