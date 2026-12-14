package io.joern.javasrc2cpg.querying.dataflow

import io.joern.dataflowengineoss.language.*
import io.joern.javasrc2cpg.testfixtures.JavaDataflowFixture
import io.shiftleft.semanticcpg.language.*

class UnresolvedStaticWildcardImportTests extends JavaDataflowFixture {

  behavior of "Dataflow in a file with an unresolved static wildcard import"

  override val code: String =
    """
      |package repro;
      |
      |import static org.hamcrest.Matchers.*;
      |
      |public class ReproTest {
      |    public void report(int value) {
      |        int doubled = value * 2;
      |        System.out.println(doubled);
      |    }
      |}
      |""".stripMargin

  it should "complete the reaching definitions pass and find the flow" in {
    cpg.typeRef.filter(_.evalTypeOut.isEmpty).size shouldBe 0
    val source = cpg.method.name("report").parameter.name("value")
    val sink   = cpg.method.name("report").call.name("println").argument(1)
    sink.reachableBy(source).size shouldBe 1
  }
}
