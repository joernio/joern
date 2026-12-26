package io.joern.x2cpg.passes

import flatgraph.misc.TestUtils.*
import io.joern.x2cpg.passes.controlflow.cfgcreation.Cfg.*
import io.joern.x2cpg.passes.controlflow.cfgcreation.{Cfg, CfgCreator}
import io.shiftleft.codepropertygraph.generated.nodes.*
import io.shiftleft.codepropertygraph.generated.{ControlStructureTypes, Cpg, DispatchTypes, EdgeTypes, Operators}
import io.shiftleft.semanticcpg.language.*
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

class CfgCreatorTypedEdgeTests extends AnyWordSpec with Matchers {

  private class Fixture {
    val cpg    = Cpg.empty
    val graph  = cpg.graph
    val method = graph.addNode(NewMethod().name("test").fullName("test").code("method"))
    val block  = graph.addNode(NewBlock().code("body").order(1))
    val exit   = graph.addNode(NewMethodReturn().typeFullName("void").code("exit").order(2))
    ast(method, block, exit)

    def ast(parent: AstNode, children: AstNode*): Unit =
      graph.applyDiff { builder => children.foreach(child => builder.addEdge(parent, child, EdgeTypes.AST)) }

    def edge(src: AstNode, dst: AstNode, label: String): Unit =
      graph.applyDiff(_.addEdge(src, dst, label))

    def call(code: String, order: Int = 1): Call =
      graph.addNode(NewCall().name(code).code(code).order(order))

    def literal(code: String, order: Int = 1): Literal =
      graph.addNode(NewLiteral().code(code).order(order))

    def control(kind: String, order: Int = 1): ControlStructure =
      graph.addNode(NewControlStructure().controlStructureType(kind).code(kind).order(order))

    def body(parent: ControlStructure, children: AstNode*): Block = {
      val body = graph.addNode(NewBlock().code("loopBody").order(2))
      ast(parent, body)
      ast(body, children*)
      edge(parent, body, EdgeTypes.TRUE_BODY)
      body
    }

    def condition(parent: ControlStructure, value: Expression): Unit = {
      ast(parent, value)
      edge(parent, value, EdgeTypes.CONDITION)
    }

    def cfg(forExecution: Boolean = false, modeled: Call => Boolean = _ => false): Cfg =
      new CfgCreator(method, Cpg.newDiffGraphBuilder, forExecution, modeled).build()

    def edges: Set[(String, String, CfgEdgeType)] =
      cfg().edges.map(edge => (edge.src.code, edge.dst.code, edge.edgeType)).toSet
  }

  private def withFixture(test: Fixture => Unit): Unit = {
    val fixture = new Fixture
    try test(fixture)
    finally fixture.cpg.close()
  }

  "CfgCreator.build" should {
    "expose conditional branch types without persisting edges" in withFixture { fixture =>
      val statement = fixture.control(ControlStructureTypes.IF)
      val condition = fixture.literal("condition")
      val yes       = fixture.call("yes", 2)
      val no        = fixture.call("no", 3)
      val after     = fixture.call("after", 2)
      fixture.ast(fixture.block, statement, after)
      fixture.condition(statement, condition)
      fixture.ast(statement, yes, no)
      fixture.edge(statement, yes, EdgeTypes.TRUE_BODY)
      fixture.edge(statement, no, EdgeTypes.FALSE_BODY)

      fixture.edges should contain allOf (
        ("condition", "yes", TrueEdge),
        ("condition", "no", FalseEdge),
        ("yes", "after", AlwaysEdge),
        ("no", "after", AlwaysEdge)
      )
      fixture.method.out(EdgeTypes.CFG).toList shouldBe empty
    }

    "preserve the condition on an empty if branch" in withFixture { fixture =>
      val statement = fixture.control(ControlStructureTypes.IF)
      val condition = fixture.literal("condition")
      val yes       = fixture.call("yes", 2)
      val after     = fixture.call("after", 2)
      fixture.ast(fixture.block, statement, after)
      fixture.condition(statement, condition)
      fixture.ast(statement, yes)
      fixture.edge(statement, yes, EdgeTypes.TRUE_BODY)

      fixture.edges should contain allOf (
        ("condition", "yes", TrueEdge),
        ("condition", "after", FalseEdge),
        ("yes", "after", AlwaysEdge)
      )
    }

    "mark both outcomes of a while condition" in withFixture { fixture =>
      val statement = fixture.control(ControlStructureTypes.WHILE)
      val condition = fixture.literal("condition")
      val body      = fixture.call("body")
      val after     = fixture.call("after", 2)
      fixture.ast(fixture.block, statement, after)
      fixture.condition(statement, condition)
      fixture.body(statement, body)

      fixture.edges should contain allOf (
        ("condition", "body", TrueEdge),
        ("body", "condition", AlwaysEdge),
        ("condition", "after", FalseEdge)
      )
    }

    "retain an empty while body's true self loop" in withFixture { fixture =>
      val statement = fixture.control(ControlStructureTypes.WHILE)
      val condition = fixture.literal("condition")
      val after     = fixture.call("after", 2)
      fixture.ast(fixture.block, statement, after)
      fixture.condition(statement, condition)
      fixture.body(statement)

      fixture.edges should contain allOf (("condition", "condition", TrueEdge), ("condition", "after", FalseEdge))
    }

    "enter a while else block only when the condition is false" in withFixture { fixture =>
      val statement = fixture.control(ControlStructureTypes.WHILE)
      val condition = fixture.literal("condition")
      val body      = fixture.call("body")
      val leave     = fixture.control(ControlStructureTypes.BREAK, 2)
      val otherwise = fixture.call("otherwise", 3)
      val after     = fixture.call("after", 2)
      fixture.ast(fixture.block, statement, after)
      fixture.condition(statement, condition)
      fixture.body(statement, body, leave)
      fixture.ast(statement, otherwise)
      fixture.edge(statement, otherwise, EdgeTypes.FALSE_BODY)

      fixture.edges should contain allOf (
        ("condition", "body", TrueEdge),
        ("condition", "otherwise", FalseEdge),
        ("BREAK", "after", AlwaysEdge),
        ("otherwise", "after", AlwaysEdge)
      )
      fixture.edges should not contain (("body", "otherwise", AlwaysEdge))
      fixture.edges should not contain (("BREAK", "otherwise", AlwaysEdge))
      fixture.edges should not contain (("condition", "after", FalseEdge))
    }

    "mark logical short circuit and evaluated right operands separately" in {
      List((Operators.logicalAnd, TrueEdge, FalseEdge), (Operators.logicalOr, FalseEdge, TrueEdge)).foreach {
        case (operator, evaluateRight, bypassRight) =>
          withFixture { fixture =>
            val expression = fixture.graph.addNode(NewCall().name(operator).code("expression").order(1))
            val left       = fixture.graph.addNode(NewCall().name("left").code("left").order(1).argumentIndex(1))
            val right      = fixture.graph.addNode(NewCall().name("right").code("right").order(2).argumentIndex(2))
            fixture.ast(fixture.block, expression)
            fixture.ast(expression, left, right)
            fixture.edge(expression, left, EdgeTypes.ARGUMENT)
            fixture.edge(expression, right, EdgeTypes.ARGUMENT)

            fixture.edges should contain allOf (
              ("left", "right", evaluateRight),
              ("left", "expression", bypassRight),
              ("right", "expression", AlwaysEdge)
            )
          }
      }
    }

    "retain typed alternatives in conditional expressions" in withFixture { fixture =>
      val expression = fixture.graph.addNode(NewCall().name(Operators.conditional).code("conditional").order(1))
      val condition  = fixture.graph.addNode(NewLiteral().code("condition").order(1).argumentIndex(1))
      val yes        = fixture.graph.addNode(NewCall().name("yes").code("yes").order(2).argumentIndex(2))
      val no         = fixture.graph.addNode(NewCall().name("no").code("no").order(3).argumentIndex(3))
      fixture.ast(fixture.block, expression)
      fixture.ast(expression, condition, yes, no)
      List(condition, yes, no).foreach(fixture.edge(expression, _, EdgeTypes.ARGUMENT))

      fixture.edges should contain allOf (
        ("condition", "yes", TrueEdge),
        ("condition", "no", FalseEdge),
        ("yes", "conditional", AlwaysEdge),
        ("no", "conditional", AlwaysEdge)
      )
    }

    "retain switch case dispatch, fallthrough and default" in withFixture { fixture =>
      val statement   = fixture.control(ControlStructureTypes.SWITCH)
      val condition   = fixture.literal("condition")
      val first       = fixture.graph.addNode(NewJumpTarget().name("case 1").code("case 1").order(1))
      val firstBody   = fixture.call("first", 2)
      val default     = fixture.graph.addNode(NewJumpTarget().name("default").code("default").order(3))
      val defaultBody = fixture.call("defaultBody", 4)
      val after       = fixture.call("after", 2)
      fixture.ast(fixture.block, statement, after)
      fixture.condition(statement, condition)
      fixture.body(statement, first, firstBody, default, defaultBody)

      fixture.edges should contain allOf (
        ("condition", "case 1", CaseEdge),
        ("condition", "default", CaseEdge),
        ("first", "default", AlwaysEdge),
        ("defaultBody", "after", AlwaysEdge)
      )
      fixture.edges should not contain (("condition", "after", FalseEdge))
    }

    "retain the unmatched outcome of a switch without default" in withFixture { fixture =>
      val statement = fixture.control(ControlStructureTypes.SWITCH)
      val condition = fixture.literal("condition")
      val first     = fixture.graph.addNode(NewJumpTarget().name("case 1").code("case 1").order(1))
      val firstBody = fixture.call("first", 2)
      val after     = fixture.call("after", 2)
      fixture.ast(fixture.block, statement, after)
      fixture.condition(statement, condition)
      fixture.body(statement, first, firstBody)

      fixture.edges should contain allOf (("condition", "case 1", CaseEdge), ("condition", "after", FalseEdge))
    }

    "preserve for condition and update edges" in withFixture { fixture =>
      val statement = fixture.control(ControlStructureTypes.FOR)
      val init      = fixture.call("init", 1)
      val condition = fixture.literal("condition", 2)
      val update    = fixture.call("update", 3)
      val body      = fixture.call("body", 4)
      val after     = fixture.call("after", 2)
      fixture.ast(fixture.block, statement, after)
      fixture.ast(statement, init, condition, update, body)
      fixture.edge(statement, init, EdgeTypes.FOR_INIT)
      fixture.edge(statement, condition, EdgeTypes.CONDITION)
      fixture.edge(statement, update, EdgeTypes.FOR_UPDATE)
      fixture.edge(statement, body, EdgeTypes.FOR_BODY)

      fixture.edges should contain allOf (
        ("init", "condition", AlwaysEdge),
        ("condition", "body", TrueEdge),
        ("body", "update", AlwaysEdge),
        ("update", "condition", AlwaysEdge),
        ("condition", "after", FalseEdge)
      )
    }

    "retain an empty for body's true self loop" in withFixture { fixture =>
      val statement = fixture.control(ControlStructureTypes.FOR)
      val condition = fixture.literal("condition", 2)
      val after     = fixture.call("after", 2)
      fixture.ast(fixture.block, statement, after)
      fixture.condition(statement, condition)

      fixture.edges should contain allOf (("condition", "condition", TrueEdge), ("condition", "after", FalseEdge))
    }

    "retain infinite empty loops in the execution CFG" in withFixture { fixture =>
      val statement = fixture.control(ControlStructureTypes.FOR)
      val after     = fixture.call("after", 2)
      fixture.ast(fixture.block, statement, after)

      fixture.edges should contain(("method", "after", AlwaysEdge))
      val executionEdges =
        fixture.cfg(forExecution = true).edges.map(edge => (edge.src.code, edge.dst.code, edge.edgeType))
      executionEdges should contain allOf (("method", "FOR", AlwaysEdge), ("FOR", "FOR", AlwaysEdge))
      executionEdges should not contain (("FOR", "after", AlwaysEdge))
      executionEdges should not contain (("method", "after", AlwaysEdge))
    }

    "retain an empty do body's true self loop" in withFixture { fixture =>
      val statement = fixture.control(ControlStructureTypes.DO)
      val condition = fixture.literal("condition", 2)
      val body      = fixture.graph.addNode(NewBlock().code("doBody").order(1))
      val after     = fixture.call("after", 2)
      fixture.ast(fixture.block, statement, after)
      fixture.ast(statement, body)
      fixture.edge(statement, body, EdgeTypes.DO_BODY)
      fixture.condition(statement, condition)

      fixture.edges should contain allOf (("condition", "condition", TrueEdge), ("condition", "after", FalseEdge))
    }

    "execute macro expansions without the persisted provenance shortcut" in withFixture { fixture =>
      val macroCall =
        fixture.graph.addNode(NewCall().name("macro").code("macro").dispatchType(DispatchTypes.INLINED).order(1))
      val argument  = fixture.graph.addNode(NewLiteral().code("argument").order(1).argumentIndex(1))
      val expansion = fixture.graph.addNode(NewBlock().code("expansion").order(2))
      val operation = fixture.call("operation")
      val after     = fixture.call("after", 2)
      fixture.ast(fixture.block, macroCall, after)
      fixture.ast(macroCall, argument, expansion)
      fixture.ast(expansion, operation)
      fixture.edge(macroCall, argument, EdgeTypes.ARGUMENT)

      fixture.edges should contain allOf (
        ("macro", "operation", AlwaysEdge),
        ("macro", "after", AlwaysEdge),
        ("operation", "after", AlwaysEdge)
      )
      val executionEdges =
        fixture.cfg(forExecution = true).edges.map(edge => (edge.src.code, edge.dst.code, edge.edgeType))
      executionEdges should contain allOf (("macro", "operation", AlwaysEdge), ("operation", "after", AlwaysEdge))
      executionEdges should not contain (("macro", "after", AlwaysEdge))
    }

    "execute macro arguments through the expansion without evaluating their clones" in withFixture { fixture =>
      val macroCall =
        fixture.graph.addNode(NewCall().name("macro").code("macro").dispatchType(DispatchTypes.INLINED).order(1))
      val argument =
        fixture.graph.addNode(NewCall().name("argumentEffect").code("argumentEffect").order(1).argumentIndex(1))
      val expansion = fixture.graph.addNode(NewBlock().code("expansion").order(2))
      val operation = fixture.call("expandedEffect")
      fixture.ast(fixture.block, macroCall)
      fixture.ast(macroCall, argument, expansion)
      fixture.ast(expansion, operation)
      fixture.edge(macroCall, argument, EdgeTypes.ARGUMENT)

      fixture.edges should contain allOf (
        ("method", "argumentEffect", AlwaysEdge),
        ("argumentEffect", "macro", AlwaysEdge),
        ("macro", "expandedEffect", AlwaysEdge)
      )
      val execution = fixture.cfg(forExecution = true)
      execution.entryNode shouldBe Some(fixture.method)
      execution.edges.map(edge => (edge.src.code, edge.dst.code, edge.edgeType)) should contain allOf (
        ("method", "macro", AlwaysEdge),
        ("macro", "expandedEffect", AlwaysEdge)
      )
      execution.edges.exists(edge => edge.src == argument || edge.dst == argument) shouldBe false
    }

    "evaluate modeled calls in argument index order without callee expansion" in withFixture { fixture =>
      val modeledCall =
        fixture.graph.addNode(NewCall().name("modeled").code("modeled").order(1))
      val secondInAst =
        fixture.graph.addNode(NewLiteral().code("second").order(2).argumentIndex(2))
      val firstInAst =
        fixture.graph.addNode(NewLiteral().code("first").order(1).argumentIndex(1))
      val calleeBody = fixture.call("calleeBody", 2)
      fixture.ast(fixture.block, modeledCall, calleeBody)
      fixture.ast(modeledCall, firstInAst, secondInAst)
      fixture.edge(modeledCall, firstInAst, EdgeTypes.ARGUMENT)
      fixture.edge(modeledCall, secondInAst, EdgeTypes.ARGUMENT)

      val modeledPredicate: Call => Boolean = call => call.name == "modeled"
      val execution                         = fixture.cfg(forExecution = true, modeled = modeledPredicate)
      val edgeTriples                       =
        execution.edges.map(edge => (edge.src.code, edge.dst.code, edge.edgeType)).toSet

      edgeTriples should contain allOf (
        ("method", "first", AlwaysEdge),
        ("first", "second", AlwaysEdge),
        ("second", "modeled", AlwaysEdge),
        ("modeled", "calleeBody", AlwaysEdge),
        ("calleeBody", "exit", AlwaysEdge)
      )
      def successors(code: String): List[String] =
        execution.edges.filter(_.src.code == code).map(_.dst.code)
      successors("method") shouldBe List("first")
      successors("first") shouldBe List("second")
      successors("second") shouldBe List("modeled")
    }

    "route explicitly modeled inlined calls through arguments instead of expansion bodies" in withFixture { fixture =>
      val macroCall =
        fixture.graph.addNode(NewCall().name("macro").code("macro").dispatchType(DispatchTypes.INLINED).order(1))
      val argument =
        fixture.graph.addNode(NewCall().name("argumentEffect").code("argumentEffect").order(1).argumentIndex(1))
      val expansion = fixture.graph.addNode(NewBlock().code("expansion").order(2))
      val operation = fixture.call("expandedEffect")
      fixture.ast(fixture.block, macroCall)
      fixture.ast(macroCall, argument, expansion)
      fixture.ast(expansion, operation)
      fixture.edge(macroCall, argument, EdgeTypes.ARGUMENT)

      val modeledMacro: Call => Boolean = call => call.name == "macro"
      val execution                     = fixture.cfg(forExecution = true, modeled = modeledMacro)
      val reachedCodes                  = execution.edges.flatMap(edge => List(edge.src.code, edge.dst.code)).toSet

      reachedCodes should contain allOf ("method", "argumentEffect", "macro")
      reachedCodes should not contain "expandedEffect"
      execution.edges.exists(edge => edge.src == argument || edge.dst == argument) shouldBe true
    }

    "preserve unmodeled call CFG when forExecution is true but modeled returns false" in withFixture { fixture =>
      val macroCall =
        fixture.graph.addNode(NewCall().name("macro").code("macro").dispatchType(DispatchTypes.INLINED).order(1))
      val argument  = fixture.graph.addNode(NewLiteral().code("argument").order(1).argumentIndex(1))
      val expansion = fixture.graph.addNode(NewBlock().code("expansion").order(2))
      val operation = fixture.call("operation")
      fixture.ast(fixture.block, macroCall)
      fixture.ast(macroCall, argument, expansion)
      fixture.ast(expansion, operation)
      fixture.edge(macroCall, argument, EdgeTypes.ARGUMENT)

      val executionEdges =
        fixture.cfg(forExecution = true).edges.map(edge => (edge.src.code, edge.dst.code, edge.edgeType))

      executionEdges should contain allOf (("macro", "operation", AlwaysEdge), ("operation", "exit", AlwaysEdge))
    }
  }
}
