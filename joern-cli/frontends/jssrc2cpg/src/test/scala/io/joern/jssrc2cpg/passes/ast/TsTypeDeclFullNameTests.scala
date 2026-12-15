package io.joern.jssrc2cpg.passes.ast

import io.joern.jssrc2cpg.testfixtures.JsSrc2CpgSuite
import io.shiftleft.codepropertygraph.generated.Cpg
import io.shiftleft.semanticcpg.language.*

import java.util.regex.Pattern as Regex

class TsTypeDeclFullNameTests extends JsSrc2CpgSuite(".ts") {

  private def fileTypeDeclFullNames(cpg: Cpg, name: String): List[String] =
    cpg.typeDecl.fullName.filter(_.matches(s"Test0\\.ts::program:${Regex.quote(name)}(<duplicate>\\d+)?")).l.sorted

  "TYPE_DECL full names of TS types that share their name with a value" should {

    "stay unique for an interface declared before a function of the same name" in {
      val cpg = code("""
          |interface Props {
          |  name: string;
          |}
          |function Props(props: Props) {}
          |""".stripMargin)
      fileTypeDeclFullNames(cpg, "Props") shouldBe List(
        "Test0.ts::program:Props",
        "Test0.ts::program:Props<duplicate>0"
      )
      cpg.typeDecl.fullNameExact("Test0.ts::program:Props").code.l shouldBe List("Props")
      cpg.typeDecl.fullNameExact("Test0.ts::program:Props<duplicate>0").code.l shouldBe List("interface Props")
      cpg.method.nameExact("Props").fullName.l shouldBe List("Test0.ts::program:Props")
    }

    "stay unique for an interface declared after a function of the same name" in {
      val cpg = code("""
          |function Props(props: Props) {}
          |interface Props {
          |  name: string;
          |}
          |""".stripMargin)
      cpg.typeDecl.fullNameExact("Test0.ts::program:Props").code.l shouldBe List("Props")
      cpg.typeDecl.fullNameExact("Test0.ts::program:Props<duplicate>0").code.l shouldBe List("interface Props")
      cpg.method.nameExact("Props").fullName.l shouldBe List("Test0.ts::program:Props")
    }

    "stay unique for a type alias and a function of the same name" in {
      val cpg = code("""
          |type Value = { value: string };
          |function Value({ value }: Value) {}
          |""".stripMargin)
      cpg.typeDecl.fullNameExact("Test0.ts::program:Value").code.l shouldBe List("Value")
      fileTypeDeclFullNames(cpg, "Value") shouldBe List(
        "Test0.ts::program:Value",
        "Test0.ts::program:Value<duplicate>0"
      )
      cpg.method.nameExact("Value").fullName.l shouldBe List("Test0.ts::program:Value")
    }

    "stay unique for a class and an interface of the same name in either order" in {
      val interfaceFirst = code("""
          |interface Foo { a: string }
          |class Foo { b: string }
          |""".stripMargin)
      interfaceFirst.typeDecl.fullNameExact("Test0.ts::program:Foo").code.l shouldBe List("class Foo")
      interfaceFirst.typeDecl.fullNameExact("Test0.ts::program:Foo<duplicate>0").code.l shouldBe List("interface Foo")

      val classFirst = code("""
          |class Foo { b: string }
          |interface Foo { a: string }
          |""".stripMargin)
      classFirst.typeDecl.fullNameExact("Test0.ts::program:Foo").code.l shouldBe List("class Foo")
      classFirst.typeDecl.fullNameExact("Test0.ts::program:Foo<duplicate>0").code.l shouldBe List("interface Foo")
    }

    "stay unique for an enum and an interface of the same name" in {
      val cpg = code("""
          |interface Level { a: string }
          |enum Level { Low, High }
          |""".stripMargin)
      cpg.typeDecl.fullNameExact("Test0.ts::program:Level").code.l shouldBe List("enum Level")
      cpg.typeDecl.fullNameExact("Test0.ts::program:Level<duplicate>0").code.l shouldBe List("interface Level")
    }

    "stay unique for merged interfaces" in {
      val cpg = code("""
          |interface Window { a: string }
          |interface Window { b: string }
          |""".stripMargin)
      fileTypeDeclFullNames(cpg, "Window") shouldBe List(
        "Test0.ts::program:Window",
        "Test0.ts::program:Window<duplicate>0"
      )
    }

    "not change for types that do not share their name with anything" in {
      val cpg = code("""
          |interface Props { name: string }
          |type Value = { value: string };
          |function render(props: Props, value: Value) {}
          |""".stripMargin)
      fileTypeDeclFullNames(cpg, "Props") shouldBe List("Test0.ts::program:Props")
      fileTypeDeclFullNames(cpg, "Value") shouldBe List("Test0.ts::program:Value")
    }
  }

  "TYPE_DECLs for the target of a type alias" should {

    "stay unique for several aliases of the same target" in {
      val cpg = code("""
          |export type A = Record<string, never>;
          |export type B = Record<string, never>;
          |""".stripMargin)
      cpg.typeDecl.nameExact("A").fullName.l shouldBe List("Test0.ts::program:A")
      cpg.typeDecl.nameExact("B").fullName.l shouldBe List("Test0.ts::program:B")
      fileTypeDeclFullNames(cpg, "Record<string, ANY>") shouldBe List(
        "Test0.ts::program:Record<string, ANY>",
        "Test0.ts::program:Record<string, ANY><duplicate>0"
      )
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
