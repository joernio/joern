package io.joern.jssrc2cpg.passes.ast

import io.joern.jssrc2cpg.testfixtures.JsSrc2CpgSuite
import io.shiftleft.codepropertygraph.generated.Cpg
import io.shiftleft.semanticcpg.language.*

import java.util.regex.Pattern as Regex

class TsTypeDeclFullNameTests extends JsSrc2CpgSuite(".ts") {

  private def fileTypeDeclFullNames(cpg: Cpg, name: String): List[String] =
    cpg.typeDecl.fullName
      .filter(_.matches(s"Test0\\.ts::program:${Regex.quote(name)}(<interface>|<type>)?\\d*"))
      .l
      .sorted

  "TYPE_DECL full names of TS types that share their name with a value" should {

    "be unique for an interface declared before a function of the same name" in {
      val cpg = code("""
          |interface Props {
          |  name: string;
          |}
          |function Props(props: Props) {}
          |""".stripMargin)
      fileTypeDeclFullNames(cpg, "Props") shouldBe List("Test0.ts::program:Props", "Test0.ts::program:Props<interface>")
      cpg.typeDecl.fullNameExact("Test0.ts::program:Props").code.l shouldBe List("Props")
      cpg.typeDecl.fullNameExact("Test0.ts::program:Props<interface>").code.l shouldBe List("interface Props")
      cpg.method.nameExact("Props").fullName.l shouldBe List("Test0.ts::program:Props")
    }

    "be unique for an interface declared after a function of the same name" in {
      val cpg = code("""
          |function Props(props: Props) {}
          |interface Props {
          |  name: string;
          |}
          |""".stripMargin)
      cpg.typeDecl.fullNameExact("Test0.ts::program:Props").code.l shouldBe List("Props")
      cpg.typeDecl.fullNameExact("Test0.ts::program:Props<interface>").code.l shouldBe List("interface Props")
      cpg.method.nameExact("Props").fullName.l shouldBe List("Test0.ts::program:Props")
    }

    "be unique for a type alias and a function of the same name" in {
      val cpg = code("""
          |type Value = { value: string };
          |function Value({ value }: Value) {}
          |""".stripMargin)
      cpg.typeDecl.fullNameExact("Test0.ts::program:Value").code.l shouldBe List("Value")
      cpg.typeDecl.fullNameExact("Test0.ts::program:Value<type>").code.l shouldBe List(
        "type Value = { value: string };"
      )
      cpg.method.nameExact("Value").fullName.l shouldBe List("Test0.ts::program:Value")
    }

    "be unique for a class and an interface of the same name in either order" in {
      val interfaceFirst = code("""
          |interface Foo { a: string }
          |class Foo { b: string }
          |""".stripMargin)
      interfaceFirst.typeDecl.fullNameExact("Test0.ts::program:Foo").code.l shouldBe List("class Foo")
      interfaceFirst.typeDecl.fullNameExact("Test0.ts::program:Foo<interface>").code.l shouldBe List("interface Foo")

      val classFirst = code("""
          |class Foo { b: string }
          |interface Foo { a: string }
          |""".stripMargin)
      classFirst.typeDecl.fullNameExact("Test0.ts::program:Foo").code.l shouldBe List("class Foo")
      classFirst.typeDecl.fullNameExact("Test0.ts::program:Foo<interface>").code.l shouldBe List("interface Foo")
    }

    "be unique for an enum and an interface of the same name" in {
      val cpg = code("""
          |interface Level { a: string }
          |enum Level { Low, High }
          |""".stripMargin)
      cpg.typeDecl.fullNameExact("Test0.ts::program:Level").code.l shouldBe List("enum Level")
      cpg.typeDecl.fullNameExact("Test0.ts::program:Level<interface>").code.l shouldBe List("interface Level")
    }

    "be unique for merged interfaces" in {
      val cpg = code("""
          |interface Window { a: string }
          |interface Window { b: string }
          |""".stripMargin)
      fileTypeDeclFullNames(cpg, "Window") shouldBe List(
        "Test0.ts::program:Window<interface>",
        "Test0.ts::program:Window<interface>1"
      )
    }

    "only get the suffix for types that exist for the type checker" in {
      val cpg = code("""
          |interface Props { name: string }
          |type Value = { value: string };
          |class Impl {}
          |enum Level { Low }
          |function render(props: Props, value: Value) {}
          |""".stripMargin)
      fileTypeDeclFullNames(cpg, "Props") shouldBe List("Test0.ts::program:Props<interface>")
      fileTypeDeclFullNames(cpg, "Value") shouldBe List("Test0.ts::program:Value<type>")
      fileTypeDeclFullNames(cpg, "Impl") shouldBe List("Test0.ts::program:Impl")
      fileTypeDeclFullNames(cpg, "Level") shouldBe List("Test0.ts::program:Level")
    }
  }

  "TYPE_DECLs for the target of a type alias" should {

    "be unique for several aliases of the same target" in {
      val cpg = code("""
          |export type A = Record<string, never>;
          |export type B = Record<string, never>;
          |""".stripMargin)
      cpg.typeDecl.nameExact("A").fullName.l shouldBe List("Test0.ts::program:A<type>")
      cpg.typeDecl.nameExact("B").fullName.l shouldBe List("Test0.ts::program:B<type>")
      fileTypeDeclFullNames(cpg, "Record<string, ANY>") shouldBe List(
        "Test0.ts::program:Record<string, ANY><type>",
        "Test0.ts::program:Record<string, ANY><type>1"
      )
    }
  }

  "METHOD full names of interface members" should {

    "not collide with the members of a class of the same name declared after the interface" in {
      val cpg = code("""
          |interface A {
          |  foo(a: string): void;
          |}
          |class A {
          |  foo(a: any) {}
          |}
          |""".stripMargin)
      cpg.method.nameExact("foo").fullName.sorted.l shouldBe List(
        "Test0.ts::program:A:foo",
        "Test0.ts::program:A<interface>:foo"
      )
      cpg.method.fullNameExact("Test0.ts::program:A<interface>:foo").lineNumber.l shouldBe List(3)
      cpg.method.fullNameExact("Test0.ts::program:A:foo").lineNumber.l shouldBe List(6)
    }

    "not collide with the members of a class of the same name declared before the interface" in {
      val cpg = code("""
          |class A {
          |  foo(a: any) {}
          |}
          |interface A {
          |  foo(a: string): void;
          |}
          |""".stripMargin)
      cpg.method.fullNameExact("Test0.ts::program:A:foo").lineNumber.l shouldBe List(3)
      cpg.method.fullNameExact("Test0.ts::program:A<interface>:foo").lineNumber.l shouldBe List(6)
    }

    "not collide with the constructor of a class of the same name" in {
      val cpg = code("""
          |interface A {}
          |class A {}
          |""".stripMargin)
      cpg.method.nameExact("<init>").fullName.sorted.l shouldBe List(
        "Test0.ts::program:A:<init>",
        "Test0.ts::program:A<interface>:<init>"
      )
    }

    "stay in the namespace of their interface for merged interfaces" in {
      val cpg = code("""
          |interface Window {
          |  foo(a: string): void;
          |}
          |interface Window {
          |  bar(a: string): void;
          |}
          |""".stripMargin)
      cpg.method.nameExact("foo").fullName.l shouldBe List("Test0.ts::program:Window<interface>:foo")
      cpg.method.nameExact("bar").fullName.l shouldBe List("Test0.ts::program:Window<interface>:bar")
    }
  }

  "Overload signatures with destructured parameters" should {

    "not leave identifiers without an AST parent behind" in {
      val cpg = code("""
          |function foo(a: string, { x, y }: { x: number; y: number }): void;
          |function foo(a: string, [first, second]: number[]): void;
          |function foo(a: string, other: any): void {}
          |""".stripMargin)
      cpg.identifier.filter(_._astIn.isEmpty).name.l shouldBe Nil
      cpg.local.nameExact("x").l shouldBe Nil
    }
  }
}
