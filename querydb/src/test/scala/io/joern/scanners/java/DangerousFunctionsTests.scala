package io.joern.scanners.java

import io.joern.suites.JavaQueryTestSuite

class DangerousFunctionsTests extends JavaQueryTestSuite(DangerousFunctions) {

  "the `execUsed` query" when {
    "find all overloads of `Runtime.exec`" in {
      val cpg = code("""
          |public class Foo {
          |  public void run(String[] args) throws Exception {
          |    Runtime.getRuntime().exec("ls");
          |    Runtime.getRuntime().exec(args);
          |  }
          |}
          |""".stripMargin)
      val query   = queryBundle.execUsed()
      val results = findMatchingCalls(cpg, query)
      results shouldBe List("Runtime.getRuntime().exec(\"ls\")", "Runtime.getRuntime().exec(args)")
    }

    "ignore other methods" in {
      val cpg = code("""
          |public class Foo {
          |  public void exec(String command) {}
          |  public void run() throws Exception {
          |    exec("ls");
          |    Runtime.getRuntime().availableProcessors();
          |    new ProcessBuilder("ls").start();
          |  }
          |}
          |""".stripMargin)
      val query   = queryBundle.execUsed()
      val results = findMatchingCalls(cpg, query)
      results shouldBe List()
    }
  }
}
