package io.joern.rust2cpg.passes.ast

import io.joern.rust2cpg.testfixtures.Rust2CpgSuite
import io.shiftleft.codepropertygraph.generated.{DispatchTypes, ModifierTypes, Operators}
import io.shiftleft.codepropertygraph.generated.nodes.*
import io.shiftleft.semanticcpg.language.*

class EnumTests extends Rust2CpgSuite(noSysRoot = true) {

  "unit variant" should {
    val cpg = code("""
        |enum Color { Red, Green }
        |fn main() {
        |  let c = Color::Red;
        |}
        |""".stripMargin)

    "have correct fullName" in {
      cpg.typeDecl.nameExact("Color").fullName.l shouldBe List("rust2cpgtest::Color")
    }

    "have correct variant fullNames" in {
      cpg.typeDecl.nameExact("Red").fullName.l shouldBe List("rust2cpgtest::Color::Red")
      cpg.typeDecl.nameExact("Green").fullName.l shouldBe List("rust2cpgtest::Color::Green")
    }

    "have correct inheritsFrom" in {
      cpg.typeDecl.fullNameExact("rust2cpgtest::Color::Red").inheritsFromTypeFullName.l shouldBe List(
        "rust2cpgtest::Color"
      )
      cpg.typeDecl.fullNameExact("rust2cpgtest::Color::Green").inheritsFromTypeFullName.l shouldBe List(
        "rust2cpgtest::Color"
      )
    }

    "have correct constructor" in {
      inside(cpg.typeDecl.nameExact("Red").method.l) { case init :: Nil =>
        init.name shouldBe "<init>"
        init.fullName shouldBe "rust2cpgtest::Color::Red::<init>"
        init.modifier.modifierType.l shouldBe List(ModifierTypes.CONSTRUCTOR)
        init.methodReturn.typeFullName shouldBe "()"
      }
      inside(cpg.typeDecl.nameExact("Green").method.l) { case init :: Nil =>
        init.name shouldBe "<init>"
        init.fullName shouldBe "rust2cpgtest::Color::Green::<init>"
        init.modifier.modifierType.l shouldBe List(ModifierTypes.CONSTRUCTOR)
        init.methodReturn.typeFullName shouldBe "()"
      }
    }

    "have correct constructor parameters" in {
      inside(cpg.typeDecl.nameExact("Red").method.parameter.l) { case self :: Nil =>
        self.name shouldBe "self"
        self.index shouldBe 0
        self.typeFullName shouldBe "rust2cpgtest::Color::Red"
      }
      inside(cpg.typeDecl.nameExact("Green").method.parameter.l) { case self :: Nil =>
        self.name shouldBe "self"
        self.index shouldBe 0
        self.typeFullName shouldBe "rust2cpgtest::Color::Green"
      }
    }

    "have correct constructor call" in {
      inside(cpg.assignment.where(_.target.isIdentifier.nameExact("c")).source.l) { case (block: Block) :: Nil =>
        block.code shouldBe "Color::Red"
        block.typeFullName shouldBe "rust2cpgtest::Color"

        inside(block.astChildren.l) {
          case (local: Local) :: (allocAssign: Call) :: (init: Call) :: (ret: Identifier) :: Nil =>
            local.name shouldBe "<tmp>0"
            local.typeFullName shouldBe "rust2cpgtest::Color"

            allocAssign.methodFullName shouldBe Operators.assignment
            allocAssign.code shouldBe s"<tmp>0 = ${Operators.alloc}"

            init.name shouldBe "<init>"
            init.methodFullName shouldBe "rust2cpgtest::Color::Red::<init>"
            init.code shouldBe "Color::Red"
            init.dispatchType shouldBe DispatchTypes.STATIC_DISPATCH
            init.typeFullName shouldBe "()"

            inside(init.argument.sortBy(_.argumentIndex).l) { case (tmp: Identifier) :: Nil =>
              tmp.name shouldBe "<tmp>0"
              tmp.typeFullName shouldBe "rust2cpgtest::Color"
            }

            ret.name shouldBe "<tmp>0"
            ret.typeFullName shouldBe "rust2cpgtest::Color"
        }
      }
    }
  }

  "module-qualified unit variant" should {
    val cpg = code("""
        |mod m {
        |  pub enum Color { Red }
        |}
        |fn main() {
        |  let c = m::Color::Red;
        |}
        |""".stripMargin)

    "have correct fullName" in {
      cpg.typeDecl.nameExact("Color").fullName.l shouldBe List("rust2cpgtest::m::Color")
    }

    "have correct variant fullName" in {
      cpg.typeDecl.nameExact("Red").fullName.l shouldBe List("rust2cpgtest::m::Color::Red")
    }

    "have correct constructor call" in {
      inside(cpg.assignment.where(_.target.isIdentifier.nameExact("c")).source.l) { case (block: Block) :: Nil =>
        block.code shouldBe "m::Color::Red"
        block.typeFullName shouldBe "rust2cpgtest::m::Color"

        inside(block.astChildren.isCall.nameExact("<init>").l) { case init :: Nil =>
          init.methodFullName shouldBe "rust2cpgtest::m::Color::Red::<init>"
          init.code shouldBe "m::Color::Red"
        }
      }
    }
  }

  "self-qualified unit variant" should {
    val cpg = code("""
        |enum Color { Red }
        |impl Color {
        |  fn red() -> Color { Self::Red }
        |}
        |""".stripMargin)

    "have correct fullName" in {
      cpg.typeDecl.nameExact("Color").fullName.l shouldBe List("rust2cpgtest::Color")
    }

    "have correct variant fullName" in {
      cpg.typeDecl.nameExact("Red").fullName.l shouldBe List("rust2cpgtest::Color::Red")
    }

    "have correct constructor call" in {
      inside(cpg.method.nameExact("red").ast.isCall.nameExact("<init>").l) { case init :: Nil =>
        init.methodFullName shouldBe "rust2cpgtest::Color::Red::<init>"
        init.code shouldBe "Self::Red"
      }
    }
  }

  "glob-imported unit variant" should {
    val cpg = code("""
        |enum Color { Red, Green }
        |use Color::*;
        |fn main() {
        |  let c = Green;
        |}
        |""".stripMargin)

    "have correct constructor call" in {
      inside(cpg.assignment.where(_.target.isIdentifier.nameExact("c")).source.l) { case (block: Block) :: Nil =>
        block.code shouldBe "Green"
        block.typeFullName shouldBe "rust2cpgtest::Color"

        inside(block.astChildren.isCall.nameExact("<init>").l) { case init :: Nil =>
          init.methodFullName shouldBe "rust2cpgtest::Color::Green::<init>"
          init.code shouldBe "Green"
        }
      }
    }
  }

  "generic unit variant" should {
    val cpg = code("""
        |enum Wrapper<T> { Empty, One(T) }
        |fn main() {
        |  let w = Wrapper::<u8>::Empty;
        |}
        |""".stripMargin)

    "have correct variant fullName" in {
      cpg.typeDecl.nameExact("Empty").fullName.l shouldBe List("rust2cpgtest::Wrapper<T>::Empty")
    }

    "have correct constructor call" in {
      inside(cpg.assignment.where(_.target.isIdentifier.nameExact("w")).source.l) { case (block: Block) :: Nil =>
        block.code shouldBe "Wrapper::<u8>::Empty"
        block.typeFullName shouldBe "rust2cpgtest::Wrapper<u8>"

        inside(block.astChildren.isCall.nameExact("<init>").l) { case init :: Nil =>
          init.methodFullName shouldBe "rust2cpgtest::Wrapper<T>::Empty::<init>"
          init.code shouldBe "Wrapper::<u8>::Empty"
        }
      }
    }
  }

  "record expression of a unit variant" should {
    val cpg = code("""
        |enum Color { Red }
        |fn main() {
        |  let c = Color::Red {};
        |}
        |""".stripMargin)

    "have correct constructor call" in {
      inside(cpg.call.nameExact("<init>").l) { case init :: Nil =>
        init.methodFullName shouldBe "rust2cpgtest::Color::Red::<init>"
      }
    }
  }

  "record variant" should {
    val cpg = code("""
        |enum Color { Named { name: i32 } }
        |fn main() {
        |  let c = Color::Named { name: 1 };
        |}
        |""".stripMargin)

    "have correct fullName" in {
      cpg.typeDecl.nameExact("Named").fullName.l shouldBe List("rust2cpgtest::Color::Named")
    }

    "have correct inheritsFrom" in {
      cpg.typeDecl
        .fullNameExact("rust2cpgtest::Color::Named")
        .inheritsFromTypeFullName
        .l shouldBe List("rust2cpgtest::Color")
    }

    "have correct members" in {
      inside(cpg.typeDecl.nameExact("Named").member.l) { case name :: Nil =>
        name.name shouldBe "name"
        name.code shouldBe "name: i32"
        name.typeFullName shouldBe "i32"
      }
    }

    "have correct constructor" in {
      inside(cpg.typeDecl.nameExact("Named").method.l) { case init :: Nil =>
        init.name shouldBe "<init>"
        init.fullName shouldBe "rust2cpgtest::Color::Named::<init>"
        init.modifier.modifierType.l shouldBe List(ModifierTypes.CONSTRUCTOR)
        init.methodReturn.typeFullName shouldBe "()"
      }
    }

    "have correct constructor parameters" in {
      inside(cpg.typeDecl.nameExact("Named").method.parameter.sortBy(_.index).l) { case self :: name :: Nil =>
        self.name shouldBe "self"
        self.index shouldBe 0
        self.typeFullName shouldBe "rust2cpgtest::Color::Named"
        name.name shouldBe "name"
        name.index shouldBe 1
        name.typeFullName shouldBe "i32"
      }
    }

    "have correct field assignments" in {
      inside(cpg.typeDecl.nameExact("Named").method.body.astChildren.isCall.l) { case assign :: Nil =>
        assign.code shouldBe "self.name = name"
      }
    }

    "have correct REF edges" in {
      inside(cpg.typeDecl.nameExact("Named").method.parameter.sortBy(_.index).l) { case self :: name :: Nil =>
        self.referencingIdentifiers.inCall.code.l shouldBe List("self.name")
        name.referencingIdentifiers.inCall.code.l shouldBe List("self.name = name")
      }
    }

    "have correct constructor call" in {
      inside(cpg.call.nameExact("<init>").l) { case init :: Nil =>
        init.methodFullName shouldBe "rust2cpgtest::Color::Named::<init>"

        inside(init.argument(0)) { case tmp: Identifier =>
          tmp.name shouldBe "<tmp>0"
          tmp.typeFullName shouldBe "rust2cpgtest::Color"
        }

        inside(init.argument(1)) { case lit: Literal =>
          lit.code shouldBe "1"
          lit.argumentName shouldBe Some("name")
        }
      }
    }
  }

  "tuple variant" should {
    val cpg = code("""
        |enum Color { Rgb(i32, bool) }
        |fn main() {
        |  let c = Color::Rgb(1, true);
        |}
        |""".stripMargin)

    "have correct fullName" in {
      cpg.typeDecl.nameExact("Rgb").fullName.l shouldBe List(
        "rust2cpgtest::Color::Rgb",
        "rust2cpgtest::Color::Rgb::{fn}"
      )
    }

    "have correct inheritsFrom" in {
      cpg.typeDecl
        .fullNameExact("rust2cpgtest::Color::Rgb")
        .inheritsFromTypeFullName
        .l shouldBe List("rust2cpgtest::Color")
    }

    "have correct members" in {
      inside(cpg.typeDecl.nameExact("Rgb").member.l) { case zero :: one :: Nil =>
        zero.name shouldBe "0"
        zero.code shouldBe "i32"
        zero.typeFullName shouldBe "i32"

        one.name shouldBe "1"
        one.code shouldBe "bool"
        one.typeFullName shouldBe "bool"
      }
    }

    "have correct constructor" in {
      inside(cpg.typeDecl.nameExact("Rgb").method.l) { case init :: Nil =>
        init.name shouldBe "<init>"
        init.fullName shouldBe "rust2cpgtest::Color::Rgb::<init>"
        init.modifier.modifierType.l shouldBe List(ModifierTypes.CONSTRUCTOR)
        init.methodReturn.typeFullName shouldBe "()"
      }
    }

    "have correct constructor parameters" in {
      inside(cpg.typeDecl.nameExact("Rgb").method.parameter.sortBy(_.index).l) { case self :: zero :: one :: Nil =>
        self.name shouldBe "self"
        self.index shouldBe 0
        self.typeFullName shouldBe "rust2cpgtest::Color::Rgb"

        zero.name shouldBe "0"
        zero.index shouldBe 1
        zero.typeFullName shouldBe "i32"

        one.name shouldBe "1"
        one.index shouldBe 2
        one.typeFullName shouldBe "bool"
      }
    }

    "have correct field assignments" in {
      inside(cpg.typeDecl.nameExact("Rgb").method.body.astChildren.isCall.isAssignment.l) {
        case assignZero :: assignOne :: Nil =>
          assignZero.code shouldBe "self.0 = 0"
          assignOne.code shouldBe "self.1 = 1"
      }
    }

    "have correct REF edges" in {
      inside(cpg.typeDecl.nameExact("Rgb").method.parameter.sortBy(_.index).l) { case self :: zero :: one :: Nil =>
        self.referencingIdentifiers.inCall.code.l shouldBe List("self.0", "self.1")
        zero.referencingIdentifiers.inCall.code.l shouldBe List("self.0 = 0")
        one.referencingIdentifiers.inCall.code.l shouldBe List("self.1 = 1")
      }
      inside(cpg.method.nameExact("Rgb").parameter.sortBy(_.index).l) { case zero :: one :: Nil =>
        zero.referencingIdentifiers.inCall.code.l shouldBe List("Rgb::<init>(<tmp>0, 0, 1)")
        one.referencingIdentifiers.inCall.code.l shouldBe List("Rgb::<init>(<tmp>0, 0, 1)")
      }
    }

    "have correct ctor wrapper" in {
      inside(cpg.method.nameExact("Rgb").l) { case ctor :: Nil =>
        ctor.fullName shouldBe "rust2cpgtest::Color::Rgb"
        ctor.modifier.modifierType.l shouldBe List(ModifierTypes.VIRTUAL)
        ctor.methodReturn.typeFullName shouldBe "rust2cpgtest::Color"
      }
    }

    "have correct ctor wrapper bindings" in {
      inside(cpg.typeDecl.fullNameExact("rust2cpgtest::Color::Rgb::{fn}").methodBinding.sortBy(_.name).l) {
        case Binding(name = "", signature = "", methodFullName = "rust2cpgtest::Color::Rgb") ::
            Binding(
              name = "async_call",
              signature = "core::ops::async_function::AsyncFn",
              methodFullName = "rust2cpgtest::Color::Rgb"
            ) ::
            Binding(
              name = "async_call_mut",
              signature = "core::ops::async_function::AsyncFnMut",
              methodFullName = "rust2cpgtest::Color::Rgb"
            ) ::
            Binding(
              name = "async_call_once",
              signature = "core::ops::async_function::AsyncFnOnce",
              methodFullName = "rust2cpgtest::Color::Rgb"
            ) ::
            Binding(
              name = "call",
              signature = "core::ops::function::Fn",
              methodFullName = "rust2cpgtest::Color::Rgb"
            ) ::
            Binding(
              name = "call_mut",
              signature = "core::ops::function::FnMut",
              methodFullName = "rust2cpgtest::Color::Rgb"
            ) ::
            Binding(
              name = "call_once",
              signature = "core::ops::function::FnOnce",
              methodFullName = "rust2cpgtest::Color::Rgb"
            ) :: Nil =>
          succeed

      }

    }

    "have correct ctor wrapper parameters" in {
      inside(cpg.method.nameExact("Rgb").parameter.sortBy(_.index).l) { case zero :: one :: Nil =>
        zero.name shouldBe "0"
        zero.index shouldBe 1
        zero.typeFullName shouldBe "i32"

        one.name shouldBe "1"
        one.index shouldBe 2
        one.typeFullName shouldBe "bool"
      }
    }

    "have correct ctor wrapper body" in {
      inside(cpg.method.nameExact("Rgb").body.astChildren.isCall.l) { case allocAssign :: initCall :: Nil =>
        allocAssign.code shouldBe s"<tmp>0 = ${Operators.alloc}"
        initCall.name shouldBe "<init>"
        initCall.methodFullName shouldBe "rust2cpgtest::Color::Rgb::<init>"

        initCall.code shouldBe "Rgb::<init>(<tmp>0, 0, 1)"
        inside(initCall.argument.sortBy(_.argumentIndex).l) {
          case (tmp: Identifier) :: (zero: Identifier) :: (one: Identifier) :: Nil =>
            tmp.name shouldBe "<tmp>0"
            tmp.argumentIndex shouldBe 0
            tmp.typeFullName shouldBe "rust2cpgtest::Color::Rgb"

            zero.name shouldBe "0"
            zero.typeFullName shouldBe "i32"

            one.name shouldBe "1"
            one.typeFullName shouldBe "bool"
        }
      }
    }
  }

  "tuple variant as value" should {
    val cpg = code("""
        |enum Foo { Bar(i32) }
        |fn main() {
        |  let bar = Foo::Bar;
        |}
        |""".stripMargin)

    "have correct MethodRef" in {
      inside(cpg.assignment.where(_.target.isIdentifier.nameExact("bar")).source.l) { case (metRef: MethodRef) :: Nil =>
        metRef.code shouldBe "Foo::Bar"
        metRef.methodFullName shouldBe "rust2cpgtest::Foo::Bar"
        metRef.typeFullName shouldBe "rust2cpgtest::Foo::Bar::{fn}"
      }
    }

    "have correct REF edges" in {
      cpg.methodRef.referencedMethod.fullName.l shouldBe List("rust2cpgtest::Foo::Bar")
    }
  }

  "generic tuple enum" should {
    val cpg = code("""
        |enum Wrapper<T> { One(T) }
        |fn main() {
        |  let w = Wrapper::One(5u8);
        |}
        |""".stripMargin)

    "have correct variant fullName" in {
      cpg.typeDecl.nameExact("One").fullName.l shouldBe List(
        "rust2cpgtest::Wrapper<T>::One",
        "rust2cpgtest::Wrapper<T>::One::{fn}"
      )
    }

    "have correct inheritsFrom" in {
      cpg.typeDecl
        .fullNameExact("rust2cpgtest::Wrapper<T>::One")
        .inheritsFromTypeFullName
        .l shouldBe List("rust2cpgtest::Wrapper<T>")
    }

    "have correct ctor wrapper fullName" in {
      cpg.method.nameExact("One").fullName.l shouldBe List("rust2cpgtest::Wrapper<T>::One")
    }

    "have the same fullName as the one at the call site" in {
      cpg.call.nameExact("One").methodFullName.l shouldBe List("rust2cpgtest::Wrapper<T>::One")
    }
  }

  "generic record enum" should {
    val cpg = code("""
        |enum Foo<T> { Bar { x: T } }
        |fn main() {
        |  Foo::Bar { x: 1u8 };
        |}
        |""".stripMargin)

    "have correct constructor call" in {
      inside(cpg.call.nameExact("<init>").l) { case init :: Nil =>
        init.methodFullName shouldBe "rust2cpgtest::Foo<T>::Bar::<init>"
        init.code shouldBe "Foo::Bar { x: 1u8 }"

        inside(init.argument(0)) { case tmp: Identifier =>
          tmp.name shouldBe "<tmp>0"
          tmp.typeFullName shouldBe "rust2cpgtest::Foo<u8>"
        }

        inside(init.argument(1)) { case lit: Literal =>
          lit.code shouldBe "1u8"
          lit.argumentName shouldBe Some("x")
        }
      }
    }
  }

  "record variant pattern in an if-let" should {
    val cpg = code("""
        |enum E { A { x: i32 }, B }
        |fn foo(e: E) {
        |  if let E::A { x } = e {
        |    bar(x);
        |  }
        |}
        |""".stripMargin)

    "have correct field access" in {
      inside(cpg.assignment.where(_.target.isIdentifier.nameExact("x")).source.l) { case (fieldAccess: Call) :: Nil =>
        fieldAccess.methodFullName shouldBe Operators.fieldAccess
        fieldAccess.code shouldBe "(<tmp>0 as rust2cpgtest::E::A).x"
        fieldAccess.typeFullName shouldBe "i32"

        inside(fieldAccess.argument.sortBy(_.argumentIndex).l) { case (cast: Call) :: (field: FieldIdentifier) :: Nil =>
          field.canonicalName shouldBe "x"

          cast.methodFullName shouldBe Operators.cast
          cast.code shouldBe "(<tmp>0 as rust2cpgtest::E::A)"
          cast.typeFullName shouldBe "rust2cpgtest::E::A"

          inside(cast.argument.sortBy(_.argumentIndex).l) { case (typeRef: TypeRef) :: (tmp: Identifier) :: Nil =>
            typeRef.code shouldBe "E::A"
            typeRef.typeFullName shouldBe "rust2cpgtest::E::A"

            tmp.name shouldBe "<tmp>0"
            tmp.typeFullName shouldBe "rust2cpgtest::E"
          }
        }
      }
    }
  }

  "generic tuple variant pattern in a match arm" should {
    val cpg = code("""
        |enum E<T> { A(T, bool) }
        |fn foo(e: E<i32>) {
        |  match e {
        |  E::A(x, y) => bar(x),
        |  _ => 0,
        |  };
        |}
        |""".stripMargin)

    "have correct field accesses" in {
      inside(cpg.assignment.where(_.target.isIdentifier.nameExact("x")).source.l) { case (fieldAccess: Call) :: Nil =>
        fieldAccess.methodFullName shouldBe Operators.fieldAccess
        fieldAccess.code shouldBe "(e as rust2cpgtest::E<T>::A).0"
        fieldAccess.typeFullName shouldBe "i32"

        inside(fieldAccess.argument.sortBy(_.argumentIndex).l) { case (cast: Call) :: (field: FieldIdentifier) :: Nil =>
          field.canonicalName shouldBe "0"

          cast.methodFullName shouldBe Operators.cast
          cast.code shouldBe "(e as rust2cpgtest::E<T>::A)"
          cast.typeFullName shouldBe "rust2cpgtest::E<T>::A"

          inside(cast.argument.sortBy(_.argumentIndex).l) { case (typeRef: TypeRef) :: (ident: Identifier) :: Nil =>
            typeRef.code shouldBe "E::A"
            typeRef.typeFullName shouldBe "rust2cpgtest::E<T>::A"

            ident.name shouldBe "e"
            ident.typeFullName shouldBe "rust2cpgtest::E<i32>"
          }
        }
      }

      inside(cpg.assignment.where(_.target.isIdentifier.nameExact("y")).source.l) { case (fieldAccess: Call) :: Nil =>
        fieldAccess.methodFullName shouldBe Operators.fieldAccess
        fieldAccess.code shouldBe "(e as rust2cpgtest::E<T>::A).1"
        fieldAccess.typeFullName shouldBe "bool"

        inside(fieldAccess.argument.sortBy(_.argumentIndex).l) { case (cast: Call) :: (field: FieldIdentifier) :: Nil =>
          field.canonicalName shouldBe "1"

          cast.methodFullName shouldBe Operators.cast
          cast.code shouldBe "(e as rust2cpgtest::E<T>::A)"
          cast.typeFullName shouldBe "rust2cpgtest::E<T>::A"

          inside(cast.argument.sortBy(_.argumentIndex).l) { case (typeRef: TypeRef) :: (ident: Identifier) :: Nil =>
            typeRef.code shouldBe "E::A"
            typeRef.typeFullName shouldBe "rust2cpgtest::E<T>::A"

            ident.name shouldBe "e"
            ident.typeFullName shouldBe "rust2cpgtest::E<i32>"
          }
        }
      }
    }
  }

  "nested tuple variant patterns in a let" should {
    val cpg = code("""
        |enum E { A(i32) }
        |enum F { B(E) }
        |fn foo(value: F) {
        |  let F::B(E::A(x)) = value;
        |}
        |""".stripMargin)

    "have correct field accesses" in {
      inside(cpg.assignment.where(_.target.isIdentifier.nameExact("x")).source.l) { case (fieldAccessA: Call) :: Nil =>
        fieldAccessA.methodFullName shouldBe Operators.fieldAccess
        fieldAccessA.code shouldBe "((value as rust2cpgtest::F::B).0 as rust2cpgtest::E::A).0"
        fieldAccessA.typeFullName shouldBe "i32"

        inside(fieldAccessA.argument.sortBy(_.argumentIndex).l) {
          case (castA: Call) :: (fieldA: FieldIdentifier) :: Nil =>
            fieldA.canonicalName shouldBe "0"

            castA.methodFullName shouldBe Operators.cast
            castA.code shouldBe "((value as rust2cpgtest::F::B).0 as rust2cpgtest::E::A)"
            castA.typeFullName shouldBe "rust2cpgtest::E::A"

            inside(castA.argument.sortBy(_.argumentIndex).l) {
              case (typeRefA: TypeRef) :: (fieldAccessB: Call) :: Nil =>
                typeRefA.code shouldBe "E::A"
                typeRefA.typeFullName shouldBe "rust2cpgtest::E::A"

                fieldAccessB.methodFullName shouldBe Operators.fieldAccess
                fieldAccessB.code shouldBe "(value as rust2cpgtest::F::B).0"
                fieldAccessB.typeFullName shouldBe "rust2cpgtest::E"

                inside(fieldAccessB.argument.sortBy(_.argumentIndex).l) {
                  case (castB: Call) :: (fieldB: FieldIdentifier) :: Nil =>
                    fieldB.canonicalName shouldBe "0"

                    castB.methodFullName shouldBe Operators.cast
                    castB.code shouldBe "(value as rust2cpgtest::F::B)"
                    castB.typeFullName shouldBe "rust2cpgtest::F::B"

                    inside(castB.argument.sortBy(_.argumentIndex).l) {
                      case (typeRefB: TypeRef) :: (value: Identifier) :: Nil =>
                        typeRefB.code shouldBe "F::B"
                        typeRefB.typeFullName shouldBe "rust2cpgtest::F::B"

                        value.name shouldBe "value"
                        value.typeFullName shouldBe "rust2cpgtest::F"
                    }
                }
            }
        }
      }
    }
  }

  "same-named enums in both branches of an if" should {
    val cpg = code("""
        |fn outer(c: bool) {
        |  if c {
        |    enum Inner { Red(i32) }
        |    Inner::Red(1);
        |  } else {
        |    enum Inner { Green(bool) }
        |    Inner::Green(true);
        |  }
        |}
        |""".stripMargin)

    "have correct fullNames" in {
      inside(cpg.typeDecl.nameExact("Inner").sortBy(_.lineNumber).l) { case thenInner :: elseInner :: Nil =>
        thenInner.fullName shouldBe "rust2cpgtest::outer::Inner#1"
        elseInner.fullName shouldBe "rust2cpgtest::outer::Inner#2"
      }
    }

    "have correct variant fullNames" in {
      cpg.typeDecl.nameExact("Red").fullName.l shouldBe List(
        "rust2cpgtest::outer::Inner#1::Red",
        "rust2cpgtest::outer::Inner#1::Red::{fn}"
      )
      cpg.typeDecl.nameExact("Green").fullName.l shouldBe List(
        "rust2cpgtest::outer::Inner#2::Green",
        "rust2cpgtest::outer::Inner#2::Green::{fn}"
      )
    }

    "have correct ctor wrapper fullNames" in {
      cpg.method.nameExact("Red").fullName.l shouldBe List("rust2cpgtest::outer::Inner#1::Red")
      cpg.method.nameExact("Green").fullName.l shouldBe List("rust2cpgtest::outer::Inner#2::Green")
    }
  }

  "underscore variant" should {
    val cpg = code("""
        |enum Color { Red, _ }
        |""".stripMargin)

    // TODO: support underscore variant. Unknown for now.
    "become an unknown node" in {
      inside(cpg.typeDecl.nameExact("Color").astChildren.l) { case (red: TypeDecl) :: (underscore: Unknown) :: Nil =>
        red.fullName shouldBe "rust2cpgtest::Color::Red"
        underscore.code shouldBe "_"
      }
    }
  }
}
