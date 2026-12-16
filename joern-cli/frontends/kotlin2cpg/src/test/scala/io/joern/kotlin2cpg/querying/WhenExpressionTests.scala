package io.joern.kotlin2cpg.querying

import io.joern.kotlin2cpg.testfixtures.KotlinCode2CpgFixture
import io.shiftleft.codepropertygraph.generated.{DispatchTypes, NodeTypes, Operators}
import io.shiftleft.codepropertygraph.generated.nodes.{Block, Call, Identifier, Literal, Local, TypeRef}
import io.shiftleft.semanticcpg.language.*

class WhenExpressionTests extends KotlinCode2CpgFixture(withOssDataflow = false) {
  "CPG for code with simple `when`-expression" should {
    val cpg = code("""
        |package mypkg
        |
        |fun myfun() {
        |  val x =  Random.nextInt(0, 3)
        |  val foo = when (x) {
        |      1 -> 123
        |      2 -> 234
        |      else -> {
        |          456
        |      }
        |  }
        |  println(foo)
        |}
        | """.stripMargin)

    "contain a call node with the correct props and children set" in {
      val List(c) = cpg.call("<operator>.when").l
      c.argumentIndex shouldBe 2
      c.dispatchType shouldBe DispatchTypes.STATIC_DISPATCH

      val List(arg1: Block, arg2: Block, arg3: Block, arg4: Block) = c.argument.l: @unchecked
      arg1.argumentIndex shouldBe 1
      arg2.argumentIndex shouldBe 2
      arg3.argumentIndex shouldBe 3
      arg4.argumentIndex shouldBe 4
      val List(arg1First: Identifier) = arg1.astChildren.l: @unchecked
      arg1First.code shouldBe "x"
      val List(arg2First: Literal, arg2Second: Literal) = arg2.astChildren.l: @unchecked
      arg2First.code shouldBe "1"
      arg2Second.code shouldBe "123"
      val List(arg3First: Literal, arg3Second: Literal) = arg3.astChildren.l: @unchecked
      arg3First.code shouldBe "2"
      arg3Second.code shouldBe "234"
      val List(arg4First: Block)    = arg4.astChildren.l: @unchecked
      val List(arg4First1: Literal) = arg4First.astChildren.l: @unchecked
      arg4First1.code shouldBe "456"
    }
  }

  "CPG for code with if-else chain like `when`-expression" should {
    val cpg = code("""
        |package mypkg
        |
        |fun myfun() {
        |  val x =  true
        |  val y = false
        |  when {
        |      x -> 1
        |      y -> 2
        |      else -> 3
        |  }
        |}
        | """.stripMargin)

    "contain a call node with the correct props and children set" in {
      val List(outerConditional)                      = cpg.call(Operators.conditional).argumentIndex(-1).l
      val List(cond1, code1, nestedConditional: Call) = outerConditional.argument.l: @unchecked

      cond1.label shouldBe NodeTypes.IDENTIFIER
      cond1.code shouldBe "x"
      cond1.argumentIndex shouldBe 1

      code1.label shouldBe NodeTypes.LITERAL
      code1.code shouldBe "1"
      code1.argumentIndex shouldBe 2

      nestedConditional.argumentIndex shouldBe 3
      val List(cond2, code2, elseExpr) = nestedConditional.argument.l

      cond2.label shouldBe NodeTypes.IDENTIFIER
      cond2.code shouldBe "y"
      cond2.argumentIndex shouldBe 1

      code2.label shouldBe NodeTypes.LITERAL
      code2.code shouldBe "2"
      code2.argumentIndex shouldBe 2

      elseExpr.label shouldBe NodeTypes.LITERAL
      elseExpr.code shouldBe "3"
      elseExpr.argumentIndex shouldBe 3
    }
  }

  "CPG for code with `when` without `argument` and without `else` block" should {
    "be able to generate cpg" in {
      val cpg = code("""
          |package mypkg
          |
          |fun main() {
          |    val number = 5
          |
          |    when {
          |        number == 1 -> println("Number is 1")
          |        number == 2 -> println("Number is 2")
          |        number == 3 -> println("Number is 3")
          |    }
          |}
          |
          |""".stripMargin)

      cpg.identifier("number").nonEmpty shouldBe true
      cpg.literal("\"Number is 1\"").nonEmpty shouldBe true
    }
  }

  "smoke test for 'is'-pattern in 'when' statement" in {
    val cpg = code("""
        |package mypkg
        |
        |fun myfun() {
        |  when {
        |      "abc" is String -> 1
        |      else -> 2
        |  }
        |}
        | """.stripMargin)
    // Trigger actual cpg creation.
    cpg.graph
  }

  "smoke test for 'in'-pattern in 'when' statement" in {
    val cpg = code("""
        |package mypkg
        |
        |fun myfun() {
        |  when {
        |      "abc" in listOf<String>() -> 1
        |      else -> 2
        |  }
        |}
        | """.stripMargin)
    // Trigger actual cpg creation.
    cpg.graph
  }

  "CPG for `when`-expression with `in` and `!in` conditions" should {
    val cpg = code("""
        |package mypkg
        |
        |fun myfun(x: Int): Int {
        |  val foo = when (x) {
        |      in 1..10 -> 1
        |      !in 20..30 -> 2
        |      else -> 3
        |  }
        |  foo
        |}
        | """.stripMargin)

    "should not contain an UNKNOWN node for the `in` or `!in` keyword" in {
      cpg.unknown.codeExact("in", "!in").l shouldBe empty
    }

    "should contain one block per entry with the `in` call and the literal" in {
      val whenCalls = cpg.call("<operator>.when").l
      whenCalls.code.l shouldBe List("<operator>.when")
      val entries = whenCalls.head.argument.l
      entries.map(_.astChildren.map(child => s"${child.label}:${child.code}").toList) shouldBe List(
        List(s"${NodeTypes.IDENTIFIER}:x"),
        List(s"${NodeTypes.CALL}:in 1..10", s"${NodeTypes.LITERAL}:1"),
        List(s"${NodeTypes.CALL}:!in 20..30", s"${NodeTypes.LITERAL}:2"),
        List(s"${NodeTypes.LITERAL}:3")
      )
      entries(1).astChildren.isCall.methodFullName.l shouldBe List(Operators.in)
      entries(2).astChildren.isCall.methodFullName.l shouldBe List(Operators.notIn)
      entries(1).astChildren.isCall.argument.isCall.methodFullName.l shouldBe List(Operators.range)
      entries(2).astChildren.isCall.argument.isCall.methodFullName.l shouldBe List(Operators.range)
    }
  }

  "CPG for a `when` statement with `in`, `!in`, `is` and `!is` conditions" should {
    val cpg = code("""
        |package mypkg
        |
        |fun f(x: Any, n: Int) {
        |  when (n) {
        |    in 1..5 -> println("a")
        |    !in 6..9 -> println("b")
        |    else -> println("c")
        |  }
        |  when (x) {
        |    is String -> println("d")
        |    !is Int -> println("e")
        |    else -> println("f")
        |  }
        |}
        |""".stripMargin)

    "lower them to calls with the subject as first argument" in {
      val List(inCall)    = cpg.call.methodFullNameExact(Operators.in).l
      val List(notInCall) = cpg.call.methodFullNameExact(Operators.notIn).l
      List(inCall, notInCall).map(_.code) shouldBe List("in 1..5", "!in 6..9")
      List(inCall, notInCall).foreach { call =>
        val List(subject: Identifier, range: Call) = call.argument.l: @unchecked
        subject.code shouldBe "n"
        subject.argumentIndex shouldBe 1
        range.methodFullName shouldBe Operators.range
        range.argumentIndex shouldBe 2
      }

      val isCalls = cpg.call.methodFullNameExact(Operators.is).l.sortBy(_.code)
      isCalls.map(_.code) shouldBe List("!is Int", "is String")
      isCalls.foreach { isCall =>
        val List(subject: Identifier, typeRef: TypeRef) = isCall.argument.l: @unchecked
        subject.code shouldBe "x"
        subject.argumentIndex shouldBe 1
        typeRef.argumentIndex shouldBe 2
      }
      cpg.typeRef.code.l.sorted shouldBe List("Int", "String")
    }
  }

  "CPG for `when` with a call as subject" should {
    val cpg = code("""
        |package mypkg
        |
        |fun g(): Int = 1
        |
        |fun f() {
        |  when (g()) {
        |    in 1..5 -> println("a")
        |    else -> println("b")
        |  }
        |  val v = when (g()) {
        |    is Int -> 1
        |    else -> 2
        |  }
        |  println(v)
        |}
        |""".stripMargin)

    "evaluate the subject once into a temporary local used by the conditions" in {
      cpg.method.nameExact("f").call.nameExact("g").size shouldBe 2
      cpg.method.nameExact("f").local.name("tmp_.*").size shouldBe 2
      cpg.method.nameExact("f").call.nameExact(Operators.assignment).where(_.argument(1).code("tmp_.*")).size shouldBe 2

      val operands = cpg.call.methodFullNameExact(Operators.in, Operators.is).argument(1).isIdentifier.l
      operands.size shouldBe 2
      operands.foreach { operand =>
        operand.name should startWith("tmp_")
        operand.refsTo.l.collect { case local: Local => local.name } shouldBe List(operand.name)
      }
    }
  }

  "CPG for a `when` without subject and with several conditions in one entry" should {
    val cpg = code("""
        |package mypkg
        |
        |fun f(a: Boolean, b: Boolean): Int {
        |  return when {
        |    a, b -> 1
        |    else -> 2
        |  }
        |}
        |""".stripMargin)

    "combine the conditions with `<operator>.logicalOr`" in {
      val List(orCall) = cpg.call.methodFullNameExact(Operators.logicalOr).l
      orCall.argument.code.l shouldBe List("a", "b")
    }
  }

}
