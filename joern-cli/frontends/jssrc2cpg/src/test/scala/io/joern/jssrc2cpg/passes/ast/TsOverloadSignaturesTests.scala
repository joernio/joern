package io.joern.jssrc2cpg.passes.ast

import io.joern.jssrc2cpg.testfixtures.JsSrc2CpgSuite
import io.shiftleft.codepropertygraph.generated.Operators
import io.shiftleft.semanticcpg.language.*

class TsOverloadSignaturesTests extends JsSrc2CpgSuite(".ts") {

  "overload signatures of a function with an implementation" should {

    "not be emitted for plain function declarations" in {
      val cpg = code("""
          |function foo(a: string): void;
          |function foo(a: number): void;
          |function foo(a: any): void { a; }
          |foo(1);
          |""".stripMargin)
      cpg.method.name("foo.*").fullName.l shouldBe List("Test0.ts::program:foo")
      cpg.method.name("foo.*").parameter.name.l should contain("a")
      cpg.method.name("foo.*").lineNumber.l shouldBe List(4)
    }

    "not be emitted for exported function declarations and keep the plain name for the implementation" in {
      val cpg = code("""
          |export function foo(a: string): void;
          |export function foo(a: number): void;
          |export function foo(a: any): void { a; }
          |""".stripMargin)
      cpg.method.name("foo.*").fullName.l shouldBe List("Test0.ts::program:foo")
      cpg.methodRef.methodFullName.l shouldBe List("Test0.ts::program:foo")
      cpg.local.name.l.sorted shouldBe List("foo")
      cpg.methodRef.inCall.nameExact(Operators.assignment).argument(1).isIdentifier.name.l shouldBe List("foo")
      cpg.call.nameExact(Operators.assignment).code.filter(_.startsWith("exports.")).l shouldBe List(
        "exports.foo = foo"
      )
    }

    "not be emitted for default exported function declarations" in {
      val cpg = code("""
          |export default function foo(a: string): void;
          |export default function foo(a: any): void { a; }
          |""".stripMargin)
      cpg.method.name("foo.*").fullName.l shouldBe List("Test0.ts::program:foo")
      cpg.methodRef.methodFullName.l shouldBe List("Test0.ts::program:foo")
      cpg.local.name.l.sorted shouldBe List("foo")
    }

    "not be emitted for nested function declarations" in {
      val cpg = code("""
          |function outer() {
          |  function foo(a: string): void;
          |  function foo(a: any): void { a; }
          |  foo(1);
          |}
          |""".stripMargin)
      cpg.method.name("foo.*").fullName.l shouldBe List("Test0.ts::program:outer:foo")
    }

    "not be emitted for function declarations in a namespace" in {
      val cpg = code("""
          |namespace NS {
          |  export function foo(a: string): void;
          |  export function foo(a: any): void { a; }
          |}
          |""".stripMargin)
      cpg.method.name("foo.*").fullName.l shouldBe List("Test0.ts::program:NS:foo")
    }

    "not be emitted for method declarations of a class" in {
      val cpg = code("""
          |class A {
          |  bar(a: string): void;
          |  bar(a: number): void;
          |  bar(a: any): void { a; }
          |}
          |""".stripMargin)
      cpg.method.name("bar.*").fullName.l shouldBe List("Test0.ts::program:A:bar")
      cpg.typeDecl.nameExact("A").member.name("bar.*").name.l shouldBe List("bar")
    }

    "not be emitted for static and instance methods independently" in {
      val cpg = code("""
          |class A {
          |  static bar(a: string): void;
          |  static bar(a: any): void { a; }
          |  bar(a: number): void;
          |  bar(a: any): void { a; }
          |}
          |""".stripMargin)
      cpg.method.name("bar.*").fullName.l.sorted shouldBe List("Test0.ts::program:A:bar", "Test0.ts::program:A:bar1")
      cpg.method.nameExact("bar").lineNumber.l shouldBe List(4)
      cpg.method.nameExact("bar1").lineNumber.l shouldBe List(6)
    }

    "not be emitted for constructors of a class" in {
      val cpg = code("""
          |class A {
          |  constructor(a: string);
          |  constructor(a: number);
          |  constructor(a: any) { a; }
          |}
          |""".stripMargin)
      cpg.method.nameExact("<init>").fullName.l shouldBe List("Test0.ts::program:A:<init>")
    }
  }

  "signatures without an implementation" should {

    "still be emitted for ambient function declarations" in {
      val cpg = code("""
          |declare function foo(a: string): void;
          |""".stripMargin)
      cpg.method.name("foo.*").fullName.l shouldBe List("Test0.ts::program:foo")
    }

    "still be emitted for abstract methods" in {
      val cpg = code("""
          |abstract class A {
          |  abstract bar(a: string): void;
          |}
          |""".stripMargin)
      cpg.method.name("bar.*").fullName.l shouldBe List("Test0.ts::program:A:bar")
    }

    "still be emitted when there is no implementation" in {
      val cpg = code("""
          |declare function foo(a: string): void;
          |declare function foo(a: number): void;
          |""".stripMargin)
      cpg.method.name("foo.*").fullName.l.sorted shouldBe List("Test0.ts::program:foo", "Test0.ts::program:foo1")
    }

    "still be emitted for interface method signatures" in {
      val cpg = code("""
          |interface I {
          |  bar(a: string): void;
          |  bar(a: number): void;
          |}
          |""".stripMargin)
      cpg.method.name("bar.*").fullName.l.sorted shouldBe List(
        "Test0.ts::program:I<interface>:bar",
        "Test0.ts::program:I<interface>:bar1"
      )
    }
  }
}
