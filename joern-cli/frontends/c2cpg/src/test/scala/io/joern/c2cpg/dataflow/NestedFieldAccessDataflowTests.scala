package io.joern.c2cpg.dataflow

import io.joern.c2cpg.testfixtures.DataFlowCodeToCpgSuite
import io.joern.dataflowengineoss.language.*
import io.shiftleft.semanticcpg.language.*

class NestedFieldAccessDataflowTests extends DataFlowCodeToCpgSuite {

  "indirect nested field write" should {
    val cpg = code("""
        |struct Cell { int v; };
        |struct Task { struct Cell *c; };
        |int source();
        |void sink(int x);
        |void put(struct Task *t, int s) {
        |  t->c->v = s;
        |}
        |void foo() {
        |  struct Task task;
        |  struct Cell cell;
        |  struct Task *p = &task;
        |  task.c = &cell;
        |  put(p, source());
        |  sink(p->c->v);
        |}
        |""".stripMargin)

    "propagate across a call" in {
      val source = cpg.call.name("source")
      val sink   = cpg.call.name("sink").argument(1)
      sink.reachableByFlows(source).map(flowToResultPairs).l shouldBe List(
        List(
          ("source()", 14),
          ("put(struct Task *t, int s)", 6),
          ("t->c->v = s", 7),
          ("RET", 6),
          ("put(p, source())", 14),
          ("sink(p->c->v)", 15)
        )
      )
    }
  }

  "mixed direct and indirect nested field write" should {
    val cpg = code("""
        |struct Inner { int v; };
        |struct Mid { struct Inner *b; };
        |struct Task { struct Mid a; };
        |int source();
        |void sink(int x);
        |void put(struct Task *t, int s) {
        |  t->a.b->v = s;
        |}
        |void foo() {
        |  struct Task task;
        |  struct Task *p = &task;
        |  put(p, source());
        |  sink(p->a.b->v);
        |}
        |""".stripMargin)

    "propagate across a call" in {
      val source = cpg.call.name("source")
      val sink   = cpg.call.name("sink").argument(1)
      sink.reachableByFlows(source).map(flowToResultPairs).l shouldBe List(
        List(
          ("source()", 13),
          ("put(struct Task *t, int s)", 7),
          ("t->a.b->v = s", 8),
          ("RET", 7),
          ("put(p, source())", 13),
          ("sink(p->a.b->v)", 14)
        )
      )
    }
  }

  "indexed nested field write" should {
    val cpg = code("""
        |typedef struct {
        |  int len;
        |  int* buf;
        |} container;
        |
        |int source();
        |void sink(container* cont);
        |
        |void foo(container* c, int idx) {
        |  c->buf[idx] = source();
        |  c->buf = 0;
        |  sink(c);
        |}
        |""".stripMargin)

    "not propagate after the indexed container is overwritten" in {
      val source = cpg.method.name("source").methodReturn
      val sink   = cpg.method.name("sink").parameter
      sink.reachableByFlows(source).map(flowToResultPairs).l shouldBe List.empty
    }
  }
}
