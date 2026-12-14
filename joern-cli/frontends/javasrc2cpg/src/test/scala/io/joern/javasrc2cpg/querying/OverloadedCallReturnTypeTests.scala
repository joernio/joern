package io.joern.javasrc2cpg.querying

import io.joern.javasrc2cpg.testfixtures.JavaSrcCode2CpgFixture
import io.joern.x2cpg.Defines
import io.shiftleft.semanticcpg.language.*

class OverloadedCallReturnTypeTests extends JavaSrcCode2CpgFixture {

  private val Builds = 25

  "a call on the result of an overloaded method with unresolvable types" when {
    def methodFullNames(source: String): List[String] = {
      (1 to Builds).map(_ => code(source).cpg.call.nameExact("jsonString").methodFullName.head).distinct.sorted.toList
    }

    "overloads of the called arity agree on the return type" should {
      val source =
        """
          |import com.fasterxml.jackson.core.type.TypeReference;
          |import com.jayway.jsonpath.DocumentContext;
          |
          |public class Repro {
          |    public DocumentContext add(Object json, String path, Object data) { return null; }
          |    public String add(Object json, String path, Object data, boolean asString) { return null; }
          |    public <T> T add(Object json, String path, Object data, TypeReference<T> type) { return null; }
          |    public DocumentContext add(String json, String path, Object data) { return null; }
          |    public <T> T add(String json, String path, Object data, TypeReference<T> type) { return null; }
          |    public String add(String json, String path, Object data, boolean asString) {
          |        return add(json, path, data).jsonString();
          |    }
          |}
          |""".stripMargin

      "resolve the receiver to that return type on every build" in {
        methodFullNames(source) shouldBe List("com.jayway.jsonpath.DocumentContext.jsonString:<unresolvedSignature>(0)")
      }
    }

    "overloads of the called arity disagree on the return type" should {
      val source =
        """
          |import com.example.First;
          |import com.example.Second;
          |
          |public class Repro {
          |    public First add(String json) { return null; }
          |    public Second add(int json) { return null; }
          |    public String test(String json) {
          |        return add(json).jsonString();
          |    }
          |}
          |""".stripMargin

      "leave the receiver unresolved on every build" in {
        methodFullNames(source) shouldBe List(s"${Defines.UnresolvedNamespace}.jsonString:<unresolvedSignature>(0)")
      }
    }
  }
}
