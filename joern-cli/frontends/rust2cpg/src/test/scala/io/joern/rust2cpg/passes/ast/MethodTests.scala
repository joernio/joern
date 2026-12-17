package io.joern.rust2cpg.passes.ast

import io.joern.rust2cpg.testfixtures.Rust2CpgSuite
import io.shiftleft.codepropertygraph.generated.{DispatchTypes, NodeTypes, Operators, ModifierTypes}
import io.shiftleft.codepropertygraph.generated.nodes.*
import io.shiftleft.semanticcpg.language.*
import io.shiftleft.semanticcpg.utils.FileUtil.*

import java.nio.file.Paths

class MethodTests extends Rust2CpgSuite(noSysRoot = true) {

  "a top-level fn" should {
    val libPath = (Paths.get("src") / "lib.rs").toString
    val cpg     = code("fn main() {}")

    "have a crate-prefixed fullName" in {
      cpg.method.name("main").fullName.l shouldBe List("rust2cpgtest::main")
    }

    "be parented by the crate namespace block" in {
      inside(cpg.method.name("main").l) { case main :: Nil =>
        main.astParentType shouldBe NodeTypes.NAMESPACE_BLOCK
        main.astParentFullName shouldBe s"$libPath:rust2cpgtest"
      }
    }

    "have correct modifiers" in {
      cpg.method.name("main").modifier.modifierType.l shouldBe List(ModifierTypes.VIRTUAL)
    }

    "have correct inheritsFrom" in {
      cpg.typeDecl.fullNameExact("rust2cpgtest::main::{fn}").inheritsFromTypeFullName.l shouldBe List(
        "core::ops::async_function::AsyncFn",
        "core::ops::async_function::AsyncFnMut",
        "core::ops::async_function::AsyncFnOnce",
        "core::ops::function::Fn",
        "core::ops::function::FnMut",
        "core::ops::function::FnOnce"
      )
    }

    "have correct bindings" in {
      inside(cpg.typeDecl.fullNameExact("rust2cpgtest::main::{fn}").methodBinding.sortBy(_.name).l) {
        case Binding(name = "", signature = "", methodFullName = "rust2cpgtest::main") ::
            Binding(
              name = "async_call",
              signature = "core::ops::async_function::AsyncFn",
              methodFullName = "rust2cpgtest::main"
            ) ::
            Binding(
              name = "async_call_mut",
              signature = "core::ops::async_function::AsyncFnMut",
              methodFullName = "rust2cpgtest::main"
            ) ::
            Binding(
              name = "async_call_once",
              signature = "core::ops::async_function::AsyncFnOnce",
              methodFullName = "rust2cpgtest::main"
            ) ::
            Binding(name = "call", signature = "core::ops::function::Fn", methodFullName = "rust2cpgtest::main") ::
            Binding(
              name = "call_mut",
              signature = "core::ops::function::FnMut",
              methodFullName = "rust2cpgtest::main"
            ) ::
            Binding(
              name = "call_once",
              signature = "core::ops::function::FnOnce",
              methodFullName = "rust2cpgtest::main"
            ) :: Nil =>
          succeed
      }
    }
  }

  "a fn with a single parameter and a tail expression" should {
    val cpg = code("""
        |fn id(x: i32) -> i32 {
        | x
        |}
        |""".stripMargin)

    "have the parameter at index 1 with its declared type" in {
      inside(cpg.method.name("id").parameter.sortBy(_.order).l) { case (param: MethodParameterIn) :: Nil =>
        param.name shouldBe "x"
        param.index shouldBe 1
        param.typeFullName shouldBe "i32"
      }
    }

    "lower the tail expression into a RETURN" in {
      inside(cpg.method.name("id").block.astChildren.l) { case (ret: Return) :: Nil =>
        ret.code shouldBe "x"

        inside(ret.astChildren.l) { case (ident: Identifier) :: Nil =>
          ident.name shouldBe "x"
          ident.code shouldBe "x"
          ident.typeFullName shouldBe "i32"
        }
      }
    }

    "have correct REF edges for the parameter" in {
      cpg.method.name("id").parameter.referencingIdentifiers.lineNumber.l shouldBe List(3)
    }
  }

  "parameter shadowed by let" should {
    val cpg = code("""
        |fn f(x: i32) {
        | let y = x;
        | let x = 2;
        | let z = x;
        |}
        |""".stripMargin)

    "have correct REF edges for the parameter" in {
      cpg.method.name("f").parameter.nameExact("x").referencingIdentifiers.lineNumber.l shouldBe List(3)
    }

    "have correct REF edges for the local" in {
      cpg.method.name("f").local.nameExact("x").referencingIdentifiers.lineNumber.l shouldBe List(4, 5)
    }
  }

  "a fn with multiple parameters" should {
    val cpg = code("fn foo(p1: i32, p2: i64, p3: f32) {}")

    "preserve their order and declared types" in {
      inside(cpg.method.name("foo").parameter.sortBy(_.order).l) { case p1 :: p2 :: p3 :: Nil =>
        p1.name shouldBe "p1"
        p1.index shouldBe 1
        p1.typeFullName shouldBe "i32"

        p2.name shouldBe "p2"
        p2.index shouldBe 2
        p2.typeFullName shouldBe "i64"

        p3.name shouldBe "p3"
        p3.index shouldBe 3
        p3.typeFullName shouldBe "f32"
      }
    }
  }

  "tuple pattern parameter" should {
    val cpg = code("""
        |fn f((a, b): (i32, bool)) {
        | let c = a;
        |}
        |""".stripMargin)

    "have correct parameter" in {
      inside(cpg.method.nameExact("f").parameter.l) { case (param: MethodParameterIn) :: Nil =>
        param.name shouldBe "(a, b)"
        param.code shouldBe "(a, b): (i32, bool)"
        param.index shouldBe 1
        param.typeFullName shouldBe "(i32, bool)"
      }
    }

    "have correct locals" in {
      inside(cpg.method.nameExact("f").block.local.l) { case aLocal :: bLocal :: cLocal :: Nil =>
        aLocal.name shouldBe "a"
        aLocal.typeFullName shouldBe "i32"
        bLocal.name shouldBe "b"
        bLocal.typeFullName shouldBe "bool"
        cLocal.name shouldBe "c"
        cLocal.typeFullName shouldBe "i32"
      }
    }

    "have correct assignments" in {
      inside(cpg.method.nameExact("f").block.astChildren.isCall.l) { case aAssign :: bAssign :: cAssign :: Nil =>
        aAssign.code shouldBe "a = (a, b).0"
        bAssign.code shouldBe "b = (a, b).1"
        cAssign.code shouldBe "let c = a;"
      }
    }
  }

  "record pattern parameter" should {
    val cpg = code("""
        |struct Point { x: i32, y: bool }
        |fn f(Point { x, y }: Point) {}
        |""".stripMargin)

    "have correct parameter" in {
      inside(cpg.method.nameExact("f").parameter.l) { case (param: MethodParameterIn) :: Nil =>
        param.name shouldBe "Point { x, y }"
        param.code shouldBe "Point { x, y }: Point"
        param.index shouldBe 1
        param.typeFullName shouldBe "rust2cpgtest::Point"
      }
    }

    "have correct locals" in {
      inside(cpg.method.nameExact("f").block.local.l) { case xLocal :: yLocal :: Nil =>
        xLocal.name shouldBe "x"
        xLocal.typeFullName shouldBe "i32"

        yLocal.name shouldBe "y"
        yLocal.typeFullName shouldBe "bool"
      }
    }

    "have correct assignments" in {
      inside(cpg.method.nameExact("f").block.astChildren.isCall.l) { case xAssign :: yAssign :: Nil =>
        xAssign.code shouldBe "x = Point { x, y }.x"
        yAssign.code shouldBe "y = Point { x, y }.y"
      }
    }
  }

  "@ pattern parameter" should {
    val cpg = code("""
        |fn f(p @ (a, b): (i32, bool)) {}
        |""".stripMargin)

    "have correct parameter" in {
      inside(cpg.method.name("f").parameter.l) { case (param: MethodParameterIn) :: Nil =>
        param.name shouldBe "p"
        param.code shouldBe "p @ (a, b): (i32, bool)"
        param.typeFullName shouldBe "(i32, bool)"
      }
    }

    "have correct assignments" in {
      inside(cpg.method.name("f").block.astChildren.isCall.l) { case aAssign :: bAssign :: Nil =>
        aAssign.code shouldBe "a = p.0"
        bAssign.code shouldBe "b = p.1"
      }
    }
  }

  "reference pattern parameter" should {
    val cpg = code("""
        |fn f(&x: &i32) {}
        |""".stripMargin)

    "have correct parameter" in {
      inside(cpg.method.nameExact("f").parameter.l) { case (param: MethodParameterIn) :: Nil =>
        param.name shouldBe "&x"
        param.code shouldBe "&x: &i32"
        param.index shouldBe 1
        param.typeFullName shouldBe "&i32"
      }
    }

    "have correct locals" in {
      inside(cpg.method.nameExact("f").block.local.l) { case xLocal :: Nil =>
        xLocal.name shouldBe "x"
        xLocal.typeFullName shouldBe "i32"
      }
    }

    "have correct assignments" in {
      inside(cpg.method.nameExact("f").block.astChildren.isCall.l) { case xAssign :: Nil =>
        xAssign.code shouldBe "x = *&x"
        inside(xAssign.argument.sortBy(_.argumentIndex).l) { case (lhs: Identifier) :: (rhs: Call) :: Nil =>
          lhs.name shouldBe "x"
          lhs.typeFullName shouldBe "i32"
          rhs.methodFullName shouldBe Operators.indirection
          rhs.code shouldBe "*&x"
          rhs.typeFullName shouldBe "i32"
        }
      }
    }
  }

  "ref parameter" should {
    val cpg = code("""
        |fn f(ref x: i32) {}
        |""".stripMargin)

    "have correct parameter" in {
      inside(cpg.method.nameExact("f").parameter.l) { case (param: MethodParameterIn) :: Nil =>
        param.name shouldBe "ref x"
        param.code shouldBe "ref x: i32"
        param.index shouldBe 1
        param.typeFullName shouldBe "i32"
      }
    }

    "have correct locals" in {
      inside(cpg.method.nameExact("f").block.local.l) { case xLocal :: Nil =>
        xLocal.name shouldBe "x"
        xLocal.typeFullName shouldBe "&i32"
      }
    }

    "have correct assignments" in {
      inside(cpg.method.nameExact("f").block.astChildren.isCall.l) { case xAssign :: Nil =>
        xAssign.code shouldBe "x = &ref x"
        inside(xAssign.argument.sortBy(_.argumentIndex).l) { case (lhs: Identifier) :: (rhs: Call) :: Nil =>
          lhs.name shouldBe "x"
          lhs.typeFullName shouldBe "&i32"
          rhs.methodFullName shouldBe Operators.addressOf
          rhs.code shouldBe "&ref x"
          rhs.typeFullName shouldBe "&i32"
        }
      }
    }
  }

  "ref mut parameter" should {
    val cpg = code("""
        |fn f(ref mut x: i32) {}
        |""".stripMargin)

    "have correct parameter" in {
      inside(cpg.method.nameExact("f").parameter.l) { case (param: MethodParameterIn) :: Nil =>
        param.name shouldBe "ref mut x"
        param.code shouldBe "ref mut x: i32"
        param.index shouldBe 1
        param.typeFullName shouldBe "i32"
      }
    }

    "have correct locals" in {
      inside(cpg.method.nameExact("f").block.local.l) { case xLocal :: Nil =>
        xLocal.name shouldBe "x"
        xLocal.typeFullName shouldBe "&mut i32"
      }
    }

    "have correct assignments" in {
      inside(cpg.method.nameExact("f").block.astChildren.isCall.l) { case xAssign :: Nil =>
        xAssign.code shouldBe "x = &ref mut x"
        inside(xAssign.argument.sortBy(_.argumentIndex).l) { case (lhs: Identifier) :: (rhs: Call) :: Nil =>
          lhs.name shouldBe "x"
          lhs.typeFullName shouldBe "&mut i32"
          rhs.methodFullName shouldBe Operators.addressOf
          rhs.code shouldBe "&ref mut x"
          rhs.typeFullName shouldBe "&mut i32"
        }
      }
    }
  }

  "wildcard parameter" should {
    val cpg = code("fn f(_: i32) {}")

    "have correct parameter" in {
      inside(cpg.method.nameExact("f").parameter.l) { case (param: MethodParameterIn) :: Nil =>
        param.name shouldBe "<tmp>0"
        param.code shouldBe "_: i32"
        param.index shouldBe 1
        param.typeFullName shouldBe "i32"
      }
    }

    "have no assignments" in {
      cpg.method.nameExact("f").block.astChildren shouldBe empty
    }
  }

  "tuples of wildcards" should {
    val cpg = code("fn f((_, _): (i32, i32), (_, _): (i32, i32)) {}")

    "have correct parameters" in {
      inside(cpg.method.nameExact("f").parameter.sortBy(_.order).l) { case param1 :: param2 :: Nil =>
        param1.name shouldBe "<tmp>0"
        param1.code shouldBe "(_, _): (i32, i32)"
        param1.index shouldBe 1
        param1.typeFullName shouldBe "(i32, i32)"

        param2.name shouldBe "<tmp>1"
        param2.code shouldBe "(_, _): (i32, i32)"
        param2.index shouldBe 2
        param2.typeFullName shouldBe "(i32, i32)"
      }
    }

    "have no assignments" in {
      cpg.assignment shouldBe empty
    }
  }

  "impl Trait parameter" should {
    val cpg = code("""
        |trait Foo {}
        |trait Bar {}
        |fn f(x: impl Foo + Bar) {}
        |""".stripMargin)

    "have correct parameter" in {
      inside(cpg.method.nameExact("f").parameter.l) { case (param: MethodParameterIn) :: Nil =>
        param.name shouldBe "x"
        param.code shouldBe "x: impl Foo + Bar"
        param.index shouldBe 1
        param.typeFullName shouldBe "impl rust2cpgtest::Foo + rust2cpgtest::Bar"
      }
    }
  }

  "generic fn" should {
    val cpg = code("""
        |fn id<T>(x: T) -> T {
        | x
        |}
        |fn main() {
        | id(1);
        |}
        |""".stripMargin)

    "have generic parameters in the fullName" in {
      cpg.method.name("id").fullName.l shouldBe List("rust2cpgtest::id<T>")
    }

    "have the same fullName as the one at the call site" in {
      cpg.call.name("id").methodFullName.l shouldBe List("rust2cpgtest::id<T>")
    }
  }

  "a nested fn" should {
    val cpg = code("""
        |fn outer() {
        |    fn inner() {}
        |    inner();
        |}
        |""".stripMargin)

    "have its enclosing method's fullName as prefix" in {
      cpg.method.name("inner").fullName.l shouldBe List("rust2cpgtest::outer::inner")
    }

    "be parented by its enclosing method" in {
      inside(cpg.method.name("inner").l) { case (inner: Method) :: Nil =>
        inner.astParentType shouldBe NodeTypes.METHOD
        inner.astParentFullName shouldBe "rust2cpgtest::outer"
      }
    }

    "have correct methodFullName" in {
      inside(cpg.call.nameExact("inner").l) { case call :: Nil =>
        call.methodFullName shouldBe "rust2cpgtest::outer::inner"
        call.dispatchType shouldBe DispatchTypes.STATIC_DISPATCH
        call.argument shouldBe empty
      }
    }
  }

  "same-named nested fns in both branches of an if" should {
    val cpg = code("""
        |fn outer(c: bool) {
        |  if c {
        |    fn inner() -> i32 { 1 }
        |    inner();
        |  } else {
        |    fn inner() -> i64 { 2 }
        |    inner();
        |  }
        |}
        |""".stripMargin)

    "have correct fullNames" in {
      inside(cpg.method.nameExact("inner").sortBy(_.lineNumber).l) { case thenInner :: elseInner :: Nil =>
        thenInner.fullName shouldBe "rust2cpgtest::outer::inner#1"
        thenInner.methodReturn.typeFullName shouldBe "i32"

        elseInner.fullName shouldBe "rust2cpgtest::outer::inner#2"
        elseInner.methodReturn.typeFullName shouldBe "i64"
      }
    }

    "have correct methodFullName" in {
      inside(cpg.call.nameExact("inner").sortBy(_.lineNumber).l) { case thenCall :: elseCall :: Nil =>
        thenCall.methodFullName shouldBe "rust2cpgtest::outer::inner#1"
        elseCall.methodFullName shouldBe "rust2cpgtest::outer::inner#2"
      }
    }
  }

  "same-named mod and fn" should {
    val cpg = code("""
        |mod foo { static K: i32 = 1;}
        |fn foo() {}
        |""".stripMargin)

    "have correct typeDecl fullNames" in {
      cpg.typeDecl.nameExact("foo").fullName.sorted.l shouldBe List("rust2cpgtest::foo", "rust2cpgtest::foo::{fn}")
    }
  }

  "two build.rs files in the same workspace" should {
    val buildRs =
      """
        |fn main() {
        |  setup();
        |}
        |
        |fn setup() {}
        |""".stripMargin

    val cpg = code("fn main() {}")
      .moreCode(
        """
          |[package]
          |name = "rust2cpgtest"
          |version = "0.1.0"
          |edition = "2021"
          |
          |[workspace]
          |members = ["crates/foo", "crates/bar"]
          |""".stripMargin,
        fileName = "Cargo.toml"
      )
      .moreCode(
        """
          |[package]
          |name = "foo"
          |version = "0.1.0"
          |edition = "2021"
          |""".stripMargin,
        fileName = (Paths.get("crates") / "foo" / "Cargo.toml").toString
      )
      .moreCode("pub fn foo_fn() {}", fileName = (Paths.get("crates") / "foo" / "src" / "lib.rs").toString)
      .moreCode(buildRs, fileName = (Paths.get("crates") / "foo" / "build.rs").toString)
      .moreCode(
        """
          |[package]
          |name = "bar"
          |version = "0.1.0"
          |edition = "2021"
          |""".stripMargin,
        fileName = (Paths.get("crates") / "bar" / "Cargo.toml").toString
      )
      .moreCode("pub fn bar_fn() {}", fileName = (Paths.get("crates") / "bar" / "src" / "lib.rs").toString)
      .moreCode(buildRs, fileName = (Paths.get("crates") / "bar" / "build.rs").toString)

    "have correct fullNames" in {
      cpg.method.nameExact("main").fullName.sorted.l shouldBe List(
        "bar_build_script::main",
        "foo_build_script::main",
        "rust2cpgtest::main"
      )
      cpg.method.nameExact("setup").fullName.sorted.l shouldBe List(
        "bar_build_script::setup",
        "foo_build_script::setup"
      )
    }

    "have correct call methodFullNames inside build.rs" in {
      cpg.call.nameExact("setup").methodFullName.sorted.l shouldBe List(
        "bar_build_script::setup",
        "foo_build_script::setup"
      )
    }
  }
}
