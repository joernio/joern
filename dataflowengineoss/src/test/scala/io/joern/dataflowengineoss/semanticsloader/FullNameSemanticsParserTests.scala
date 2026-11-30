package io.joern.dataflowengineoss.semanticsloader

import io.joern.dataflowengineoss.semanticsloader.FlowPath.{FlowMapping, PassThroughMapping}
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

class FullNameSemanticsParserTests extends AnyWordSpec with Matchers {

  class Fixture() {
    val parser = new FullNameSemanticsParser()
  }

  "Parser" should {

    "parse a lone method name with new line" in new Fixture() {
      private val semantics = parser.parse("\"foo\"\n")
      semantics.size shouldBe 1
    }

    "parse a method name followed by mappings" in new Fixture() {
      private val semantics = parser.parse("\"foo\" 1->-1 2->3\n")
      semantics match {
        case List(x) =>
          x.methodFullName shouldBe "foo"
          x.mappings shouldBe List(
            FlowMapping(ParameterNode(1), ParameterNode(-1)),
            FlowMapping(ParameterNode(2), ParameterNode(3))
          )
        case _ => fail()
      }
    }

    "allow multiple new lines between semantics" in new Fixture() {
      private val semantics = parser.parse("\"foo\"\n\n\n\"bar\"")
      semantics.size shouldBe 2
    }

    "not swallow the next entry when a blank line follows a mapping" in new Fixture() {
      parser.parse("\"trim\" 1->-1\n\n\"htmlspecialchars\"\n") shouldBe List(
        FlowSemantic("trim", List(FlowMapping(1, -1))),
        FlowSemantic("htmlspecialchars", List.empty)
      )
    }

    "not swallow the next entry when a CRLF blank line follows a mapping" in new Fixture() {
      parser.parse("\"trim\" 1->-1\r\n\r\n\"htmlspecialchars\"\r\n") shouldBe List(
        FlowSemantic("trim", List(FlowMapping(1, -1))),
        FlowSemantic("htmlspecialchars", List.empty)
      )
    }

    "not swallow the next entry when a mapping is followed by trailing whitespace" in new Fixture() {
      parser.parse("\"trim\" 1->-1 \t\n\"htmlspecialchars\"\n") shouldBe List(
        FlowSemantic("trim", List(FlowMapping(1, -1))),
        FlowSemantic("htmlspecialchars", List.empty)
      )
    }

    "not swallow the next entry when it is indented" in new Fixture() {
      parser.parse("\"trim\" 1->-1\n  \"htmlspecialchars\"\n") shouldBe List(
        FlowSemantic("trim", List(FlowMapping(1, -1))),
        FlowSemantic("htmlspecialchars", List.empty)
      )
    }

    "not swallow the next entry when a comment line follows a mapping" in new Fixture() {
      parser.parse("\"trim\" 1->-1\n# comment\n\n\"htmlspecialchars\"\n") shouldBe List(
        FlowSemantic("trim", List(FlowMapping(1, -1))),
        FlowSemantic("htmlspecialchars", List.empty)
      )
    }

    "allow leading blank lines and comments before the first entry" in new Fixture() {
      parser.parse("\n\n# comment\n\n\"foo\" 1->2\n") shouldBe List(FlowSemantic("foo", List(FlowMapping(1, 2))))
    }

    "parse a lone method name even without new line" in new Fixture() {
      private val semantics = parser.parse("\"foo\"")
      semantics.size shouldBe 1
    }

    "skip invalid lines and still parse valid ones" in new Fixture() {
      private val semantics = parser.parse("\"abc\"\nfoo\n\"bar\"")
      semantics match {
        case List(x, y) =>
          x.methodFullName shouldBe "abc"
          y.methodFullName shouldBe "bar"
        case _ => fail()
      }
    }

    "parse named argument parameters" in new Fixture() {
      private val semantics = parser.parse("\"foo\" 1 \"param1\"->2 3-> 2 \"param2\"")
      semantics.size shouldBe 1
      semantics shouldBe List(FlowSemantic("foo", List(FlowMapping(1, "param1", 2), FlowMapping(3, 2, "param2"))))
    }

    "parse a passthrough mapping" in new Fixture() {
      private val semantics = parser.parse("\"foo\" PASSTHROUGH 0 -> 0")
      semantics.size shouldBe 1
      semantics shouldBe List(FlowSemantic("foo", List(PassThroughMapping, FlowMapping(0, 0))))
    }
  }

}
