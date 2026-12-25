package io.joern.scanners.c

import io.joern.console.scan.*
import io.joern.suites.CQueryTestSuite
import io.joern.x2cpg.testfixtures.TestCpg
import io.shiftleft.codepropertygraph.generated.nodes
import io.shiftleft.semanticcpg.language.*

class MissingLengthCheckTests extends CQueryTestSuite(MissingLengthCheck) {

  private def findings(testCpg: TestCpg): List[nodes.Call] = {
    val query = queryBundle.constantArrayAccessNoCheck()
    query(testCpg)
      .flatMap(_.evidence)
      .collect { case call: nodes.Call => call }
  }

  private def evidence(testCpg: TestCpg): List[String] =
    findings(testCpg).map(_.code).distinct

  "the `constantArrayAccessNoCheck` query" when {
    "reports each unchecked constant array access once" in {
      val testCpg = code("void bad(char *arr, int arrLen) { char value = arr[4]; }")
      findings(testCpg).map(_.code) shouldBe List("arr[4]")
    }

    "flags an unchecked constant array access with a matching length field" in {
      val testCpg = code("void bad(char *arr, int arrLen) { char value = arr[4]; }")
      evidence(testCpg) shouldBe List("arr[4]")
    }

    "ignores an access guarded by a sufficient length check" in {
      val testCpg = code("void guarded(char *arr, int arrLen) { if (arrLen > 4) { char value = arr[4]; } }")
      evidence(testCpg) shouldBe List()
    }

    "ignores an array access without a length field candidate" in {
      val testCpg = code("void noLength(char *arr, int other) { char value = arr[4]; }")
      evidence(testCpg) shouldBe List()
    }
  }
}
