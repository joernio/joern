package io.joern.javasrc2cpg.querying

import io.joern.javasrc2cpg.testfixtures.JavaSrcCode2CpgFixture
import io.shiftleft.codepropertygraph.generated.Operators
import io.shiftleft.semanticcpg.language.*

class CallGraphTests extends JavaSrcCode2CpgFixture {

  lazy val cpg = code("""
       |class Foo {
       | int add(int x, int y) {
       |  return x + y;
       | }
       | int main(int argc, char argv) {
       |  System.out.println(add(1+2, 3));
       | }
       |}
    """.stripMargin)

  "should find that add is called by main" in {
    cpg.method.name("add").caller.name.toSetMutable shouldBe Set("main")
  }

  "should find that main calls add and others" in {
    cpg.method.name("main").callee.name.toSetMutable shouldBe Set(
      "add",
      "println",
      Operators.fieldAccess,
      Operators.addition
    )
  }

  "should find three outgoing calls for main" in {
    cpg.method.name("main").call.code.toSetMutable shouldBe Set(
      "1 + 2",
      "this.add(1 + 2, 3)",
      "System.out",
      "System.out.println(add(1 + 2, 3))"
    )
  }

  "should find one callsite for add" in {
    cpg.method.name("add").callIn.code.toSetMutable shouldBe Set("this.add(1 + 2, 3)")
  }

  "should find that argument '1+2' is passed to parameter 'x'" in {
    cpg.parameter.name("x").argument.code.toSetMutable shouldBe Set("1 + 2")
  }

  "should allow traversing from argument to formal parameter" in {
    cpg.argument.parameter.name.toSetMutable should not be empty
  }

  "should allow traversing from argument to call" in {
    cpg.method.name("println").callIn.argument.inCall.name.toSetMutable shouldBe Set("println")
  }

  "a virtual call through a class in a package named like the method" should {
    lazy val cpg = code("""
        |package ns.v;
        |class B { void v() {} }
        |class Foo extends B {}
        |class Bar extends Foo { void v() {} }
        |class Main { void use(Foo p) { p.v(); } }
        |""".stripMargin)

    "reach the inherited method and its override" in {
      cpg.call.codeExact("p.v()").callee.fullName.l.sorted shouldBe List("ns.v.B.v:void()", "ns.v.Bar.v:void()")
    }
  }

  "a virtual call" should {
    lazy val cpg = code("""
        |class Root { void m() {} }
        |class A extends Root { void m() {} }
        |class B extends A {}
        |class C extends B { void m() {} }
        |class D extends A { void m() {} }
        |class E extends C {}
        |class Main {
        |  void viaB(B b) { b.m(); }
        |  void viaC(C c) { c.m(); }
        |  void viaA(A a) { a.m(); }
        |}
        |""".stripMargin)

    def callees(callCode: String): List[String] = cpg.call.codeExact(callCode).callee.fullName.l.sorted

    "reach the nearest inherited method and its overrides below the receiver's class" in {
      callees("b.m()") shouldBe List("A.m:void()", "C.m:void()")
    }

    "reach the receiver's own method and its overrides, not the methods it overrides" in {
      callees("c.m()") shouldBe List("C.m:void()")
      callees("a.m()") shouldBe List("A.m:void()", "C.m:void()", "D.m:void()")
    }
  }

}
