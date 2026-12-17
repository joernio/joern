package io.joern.rust2cpg.passes.ast

import io.joern.rust2cpg.testfixtures.Rust2CpgSuite
import io.shiftleft.codepropertygraph.generated.{ControlStructureTypes, Operators}
import io.shiftleft.codepropertygraph.generated.nodes.*
import io.shiftleft.semanticcpg.language.*

class MatchTests extends Rust2CpgSuite(noSysRoot = true) {

  "a match statement" should {
    val cpg = code("""
        |fn foo(x: i32) {
        |  match x {
        |  1 => one(),
        |  _ => bar(),
        |  };
        |}
        |""".stripMargin)

    "have correct children" in {
      inside(cpg.method.nameExact("foo").block.astChildren.isBlock.astChildren.l) {
        case (matchNode: ControlStructure) :: Nil =>
          matchNode.controlStructureType shouldBe ControlStructureTypes.MATCH
      }
    }

    "have correct match condition" in {
      inside(cpg.controlStructure.controlStructureTypeExact(ControlStructureTypes.MATCH).condition.l) {
        case (ident: Identifier) :: Nil =>
          ident.name shouldBe "x"
          ident.typeFullName shouldBe "i32"
      }
    }

    "have correct REF edges" in {
      cpg.method.nameExact("foo").parameter.referencingIdentifiers.lineNumber.l shouldBe List(3)
    }

    "have jump targets for each match arm" in {
      inside(cpg.controlStructure.controlStructureTypeExact(ControlStructureTypes.MATCH).whenTrue.astChildren.l) {
        case (case1: JumpTarget) :: (arm1: Block) :: (case2: JumpTarget) :: (arm2: Block) :: Nil =>
          case1.name shouldBe "case 1"
          case1.code shouldBe "1"
          inside(arm1.astChildren.l) { case (body: Call) :: Nil =>
            body.name shouldBe "one"
            body.code shouldBe "one()"
          }

          case2.name shouldBe "case _"
          case2.code shouldBe "_"
          inside(arm2.astChildren.l) { case (body: Call) :: Nil =>
            body.name shouldBe "bar"
            body.code shouldBe "bar()"
          }
      }
    }

  }

  "match on the RHS of a let" should {
    val cpg = code("""
        |fn foo(p: (i32, i32)) {
        |  let y = match p {
        |  (a, b) => a + b,
        |  _ => bar(),
        |  };
        |}
        |""".stripMargin)

    "have correct match wrapped in a block" in {
      inside(cpg.assignment.where(_.target.isIdentifier.nameExact("y")).source.l) { case (block: Block) :: Nil =>
        inside(block.astChildren.l) { case (tmpLocal: Local) :: (matchBlock: Block) :: (tmpIdent: Identifier) :: Nil =>
          tmpLocal.name shouldBe "<tmp>0"
          tmpLocal.typeFullName shouldBe "i32"
          matchBlock.astChildren.isControlStructure.controlStructureType.l shouldBe List(ControlStructureTypes.MATCH)
          tmpIdent.name shouldBe "<tmp>0"
          tmpIdent.typeFullName shouldBe "i32"
        }
      }
    }

    "have jump targets for each match arm" in {
      inside(cpg.controlStructure.controlStructureTypeExact(ControlStructureTypes.MATCH).whenTrue.astChildren.l) {
        case (case1: JumpTarget) :: (arm1: Block) :: (case2: JumpTarget) :: (arm2: Block) :: Nil =>
          case1.name shouldBe "case (a, b)"
          case1.code shouldBe "(a, b)"
          inside(arm1.astChildren.l) {
            case (aLocal: Local) :: (bLocal: Local) :: (aAssign: Call) :: (bAssign: Call) :: (body: Call) :: Nil =>
              aLocal.name shouldBe "a"
              aLocal.typeFullName shouldBe "i32"
              aAssign.code shouldBe "a = p.0"

              bLocal.name shouldBe "b"
              bLocal.typeFullName shouldBe "i32"
              bAssign.code shouldBe "b = p.1"

              body.code shouldBe "<tmp>0 = a + b"
              body.methodFullName shouldBe Operators.assignment
          }

          case2.name shouldBe "case _"
          case2.code shouldBe "_"
          inside(arm2.astChildren.l) { case (body: Call) :: Nil =>
            body.code shouldBe "<tmp>0 = bar()"
            body.methodFullName shouldBe Operators.assignment
          }
      }
    }
  }

  "match with guards in let" should {
    val cpg = code("""
        |fn main(n: i32) {
        | let x = match n { m if m > 0 => 1, _ => 2 };
        |}
        |""".stripMargin)

    "have correct locals" in {
      inside(cpg.local.sortBy(_.name).l) { case tmpLocal :: mLocal :: xLocal :: Nil =>
        tmpLocal.name shouldBe "<tmp>0"
        tmpLocal.typeFullName shouldBe "i32"

        mLocal.name shouldBe "m"
        mLocal.typeFullName shouldBe "i32"

        xLocal.name shouldBe "x"
        xLocal.typeFullName shouldBe "i32"
      }
    }

    "have correct match wrapped in a block" in {
      inside(cpg.assignment.where(_.target.isIdentifier.nameExact("x")).source.l) { case (block: Block) :: Nil =>
        inside(block.astChildren.l) { case (tmpLocal: Local) :: (matchBlock: Block) :: (tmpIdent: Identifier) :: Nil =>
          tmpLocal.name shouldBe "<tmp>0"
          matchBlock.astChildren.isControlStructure.controlStructureType.l shouldBe List(ControlStructureTypes.MATCH)
          tmpIdent.name shouldBe "<tmp>0"
        }
      }
    }

    "have correct assignments" in {
      cpg.assignment.where(_.target.isIdentifier.nameExact("m")).code.l shouldBe List("m = n")
      cpg.assignment.where(_.target.isIdentifier.nameExact("<tmp>0")).code.l shouldBe List("<tmp>0 = 1", "<tmp>0 = 2")
    }
  }

  "nested match in let" should {
    val cpg = code("""
        |fn main(n: i32, m: i32) {
        | let x = match n { 0 => match m { 0 => 1, _ => 2 }, _ => 3 };
        |}
        |""".stripMargin)

    "have correct locals" in {
      inside(cpg.local.sortBy(_.name).l) { case tmp0Local :: tmp1Local :: xLocal :: Nil =>
        tmp0Local.name shouldBe "<tmp>0"
        tmp0Local.typeFullName shouldBe "i32"

        tmp1Local.name shouldBe "<tmp>1"
        tmp1Local.typeFullName shouldBe "i32"

        xLocal.name shouldBe "x"
        xLocal.typeFullName shouldBe "i32"
      }
    }

    "have correct assignments" in {
      cpg.assignment.where(_.target.isIdentifier.nameExact("<tmp>0")).code.l shouldBe List(
        "<tmp>0 = match m { 0 => 1, _ => 2 }",
        "<tmp>0 = 3"
      )
      cpg.assignment.where(_.target.isIdentifier.nameExact("<tmp>1")).code.l shouldBe List("<tmp>1 = 1", "<tmp>1 = 2")
    }

    "have correct inner match wrapped in a block" in {
      inside(cpg.assignment.where(_.target.isIdentifier.nameExact("<tmp>0")).source.isBlock.l) { case rhsBlock :: Nil =>
        inside(rhsBlock.astChildren.l) {
          case (tmpLocal: Local) :: (matchBlock: Block) :: (tmpIdent: Identifier) :: Nil =>
            tmpLocal.name shouldBe "<tmp>1"
            matchBlock.astChildren.isControlStructure.controlStructureType.l shouldBe List(ControlStructureTypes.MATCH)
            tmpIdent.name shouldBe "<tmp>1"
        }
      }
    }
  }

  "match with block arms in let" should {
    val cpg = code("""
        |fn foo() {}
        |fn main(n: i32) {
        | let x = match n { 0 => { foo(); 1 }, _ => 2 };
        |}
        |""".stripMargin)

    "have correct locals" in {
      inside(cpg.method.nameExact("main").local.sortBy(_.name).l) { case tmpLocal :: xLocal :: Nil =>
        tmpLocal.name shouldBe "<tmp>0"
        tmpLocal.typeFullName shouldBe "i32"

        xLocal.name shouldBe "x"
        xLocal.typeFullName shouldBe "i32"
      }
    }

    "have correct match wrapped in a block" in {
      inside(cpg.assignment.where(_.target.isIdentifier.nameExact("x")).source.l) { case (block: Block) :: Nil =>
        inside(block.astChildren.l) { case (tmpLocal: Local) :: (matchBlock: Block) :: (tmpIdent: Identifier) :: Nil =>
          tmpLocal.name shouldBe "<tmp>0"
          matchBlock.astChildren.isControlStructure.controlStructureType.l shouldBe List(ControlStructureTypes.MATCH)
          tmpIdent.name shouldBe "<tmp>0"
        }
      }
    }

    "have jump targets for each match arm" in {
      inside(cpg.controlStructure.controlStructureTypeExact(ControlStructureTypes.MATCH).whenTrue.astChildren.l) {
        case (case1: JumpTarget) :: (body1: Block) :: (case2: JumpTarget) :: (body2: Block) :: Nil =>
          case1.name shouldBe "case 0"
          inside(body1.astChildren.l) { case (block: Block) :: Nil =>
            block.astChildren.isCall.code.l shouldBe List("foo()", "<tmp>0 = 1")
          }

          case2.name shouldBe "case _"
          body2.astChildren.isCall.code.l shouldBe List("<tmp>0 = 2")
      }
    }
  }

  "match returning fn" should {
    val cpg = code("""
        |fn foo() {}
        |fn bar() {}
        |fn main(n: i32) {
        | let f = match n { 0 => foo, _ => { bar } };
        |}
        |""".stripMargin)

    "have correct match wrapped in a block" in {
      inside(cpg.assignment.where(_.target.isIdentifier.nameExact("f")).source.l) { case (block: Block) :: Nil =>
        inside(block.astChildren.l) { case (tmpLocal: Local) :: (matchBlock: Block) :: (tmpIdent: Identifier) :: Nil =>
          tmpLocal.name shouldBe "<tmp>0"
          tmpLocal.typeFullName shouldBe "fn() -> ()"
          matchBlock.astChildren.isControlStructure.controlStructureType.l shouldBe List(ControlStructureTypes.MATCH)
          tmpIdent.name shouldBe "<tmp>0"
          tmpIdent.typeFullName shouldBe "fn() -> ()"
        }
      }
    }

    "have correct jump targets" in {
      inside(cpg.controlStructure.controlStructureTypeExact(ControlStructureTypes.MATCH).whenTrue.astChildren.l) {
        case (case1: JumpTarget) :: (block1: Block) :: (case2: JumpTarget) :: (block2: Block) :: Nil =>
          case1.name shouldBe "case 0"
          case1.code shouldBe "0"
          inside(block1.astChildren.l) { case (tmpAssign: Call) :: Nil =>
            tmpAssign.methodFullName shouldBe Operators.assignment
            tmpAssign.code shouldBe "<tmp>0 = foo"
            inside(tmpAssign.argument(2)) { case cast: Call =>
              cast.methodFullName shouldBe Operators.cast
              cast.code shouldBe "foo as fn() -> ()"
              cast.typeFullName shouldBe "fn() -> ()"
              inside(cast.argument.sortBy(_.argumentIndex).l) {
                case TypeRef(code = "fn() -> ()", typeFullName = "fn() -> ()") ::
                    MethodRef(
                      code = "foo",
                      methodFullName = "rust2cpgtest::foo",
                      typeFullName = "rust2cpgtest::foo::{fn}"
                    ) ::
                    Nil =>
                  succeed
              }
            }
          }

          case2.name shouldBe "case _"
          case2.code shouldBe "_"
          inside(block2.astChildren.l) { case (block: Block) :: Nil =>
            inside(block.astChildren.l) { case (tmpAssign: Call) :: Nil =>
              tmpAssign.methodFullName shouldBe Operators.assignment
              tmpAssign.code shouldBe "<tmp>0 = bar"
              inside(tmpAssign.argument(2)) { case cast: Call =>
                cast.methodFullName shouldBe Operators.cast
                cast.code shouldBe "bar as fn() -> ()"
                cast.typeFullName shouldBe "fn() -> ()"
                inside(cast.argument.sortBy(_.argumentIndex).l) {
                  case TypeRef(code = "fn() -> ()", typeFullName = "fn() -> ()") ::
                      MethodRef(
                        code = "bar",
                        methodFullName = "rust2cpgtest::bar",
                        typeFullName = "rust2cpgtest::bar::{fn}"
                      ) ::
                      Nil =>
                    succeed
                }
              }
            }
          }
      }
    }
  }

  "match with return in let" should {
    val cpg = code("""
        |fn main(n: i32) {
        | let x = match n { 0 => 1, _ => return };
        |}
        |""".stripMargin)

    "have correct jump targets" in {
      inside(cpg.controlStructure.controlStructureTypeExact(ControlStructureTypes.MATCH).whenTrue.astChildren.l) {
        case (case1: JumpTarget) :: (block1: Block) :: (case2: JumpTarget) :: (block2: Block) :: Nil =>
          case1.name shouldBe "case 0"
          case1.code shouldBe "0"
          block1.astChildren.isCall.code.l shouldBe List("<tmp>0 = 1")

          case2.name shouldBe "case _"
          case2.code shouldBe "_"
          inside(block2.astChildren.l) { case (cast: Call) :: Nil =>
            cast.methodFullName shouldBe Operators.cast
            cast.code shouldBe "return as i32"
            cast.typeFullName shouldBe "i32"
            inside(cast.argument.sortBy(_.argumentIndex).l) {
              case TypeRef(code = "i32", typeFullName = "i32") :: Return(code = "return") :: Nil => succeed
            }
          }
      }
    }
  }

  "match in tail position" should {
    val cpg = code("""
        |fn main(n: i32) -> i32 {
        | match n { 0 => 1, _ => 2 }
        |}
        |""".stripMargin)

    "have correct match wrapped in a block" in {
      inside(cpg.method.nameExact("main").ast.isReturn.astChildren.l) { case (block: Block) :: Nil =>
        inside(block.astChildren.l) { case (tmpLocal: Local) :: (matchBlock: Block) :: (tmpIdent: Identifier) :: Nil =>
          tmpLocal.name shouldBe "<tmp>0"
          tmpLocal.typeFullName shouldBe "i32"
          matchBlock.astChildren.isControlStructure.controlStructureType.l shouldBe List(ControlStructureTypes.MATCH)
          tmpIdent.name shouldBe "<tmp>0"
          tmpIdent.typeFullName shouldBe "i32"
        }
      }
    }

    "have correct assignments" in {
      cpg.assignment.where(_.target.isIdentifier.nameExact("<tmp>0")).code.l shouldBe List("<tmp>0 = 1", "<tmp>0 = 2")
    }
  }

  "match in return" should {
    val cpg = code("""
        |fn main(n: i32) -> i32 {
        | return match n { 0 => 1, _ => 2 };
        |}
        |""".stripMargin)

    "have correct match wrapped in a block" in {
      inside(cpg.method.nameExact("main").ast.isReturn.astChildren.l) { case (block: Block) :: Nil =>
        inside(block.astChildren.l) { case (tmpLocal: Local) :: (matchBlock: Block) :: (tmpIdent: Identifier) :: Nil =>
          tmpLocal.name shouldBe "<tmp>0"
          tmpLocal.typeFullName shouldBe "i32"
          matchBlock.astChildren.isControlStructure.controlStructureType.l shouldBe List(ControlStructureTypes.MATCH)
          tmpIdent.name shouldBe "<tmp>0"
          tmpIdent.typeFullName shouldBe "i32"
        }
      }
    }

    "have correct assignments" in {
      cpg.assignment.where(_.target.isIdentifier.nameExact("<tmp>0")).code.l shouldBe List("<tmp>0 = 1", "<tmp>0 = 2")
    }
  }

  "match on a call" should {
    val cpg = code("""
        |fn baz() -> i32 { 1 }
        |
        |fn foo() {
        |  match baz() {
        |  1 => one(),
        |  _ => bar(),
        |  };
        |}
        |""".stripMargin)

    "have correct children" in {
      inside(cpg.method.nameExact("foo").block.astChildren.isBlock.astChildren.l) {
        case (tmp: Local) :: (tmpAssign: Call) :: (matchNode: ControlStructure) :: Nil =>
          tmp.name shouldBe "<tmp>0"
          tmp.typeFullName shouldBe "i32"

          tmpAssign.code shouldBe "<tmp>0 = baz()"
          tmpAssign.methodFullName shouldBe Operators.assignment

          matchNode.controlStructureType shouldBe ControlStructureTypes.MATCH
      }
    }

    "have correct match condition" in {
      inside(cpg.controlStructure.controlStructureTypeExact(ControlStructureTypes.MATCH).condition.l) {
        case (tmp: Identifier) :: Nil =>
          tmp.name shouldBe "<tmp>0"
          tmp.typeFullName shouldBe "i32"
      }
    }

    "have correct REF edges" in {
      cpg.method.nameExact("foo").local.nameExact("<tmp>0").referencingIdentifiers.lineNumber.l shouldBe List(5, 5)
    }

    "have jump targets for each match arm" in {
      inside(cpg.controlStructure.controlStructureTypeExact(ControlStructureTypes.MATCH).whenTrue.astChildren.l) {
        case (case1: JumpTarget) :: (arm1: Block) :: (case2: JumpTarget) :: (arm2: Block) :: Nil =>
          case1.name shouldBe "case 1"
          case1.code shouldBe "1"
          inside(arm1.astChildren.l) { case (body: Call) :: Nil =>
            body.name shouldBe "one"
            body.code shouldBe "one()"
          }

          case2.name shouldBe "case _"
          case2.code shouldBe "_"
          inside(arm2.astChildren.l) { case (body: Call) :: Nil =>
            body.name shouldBe "bar"
            body.code shouldBe "bar()"
          }
      }
    }
  }

  "match on if-else" should {
    val cpg = code("""
        |fn main(c: bool, a: i32, b: i32) {
        | match if c { a } else { b } { 0 => one(), _ => two() };
        |}
        |""".stripMargin)

    "have correct children" in {
      inside(cpg.method.nameExact("main").block.astChildren.isBlock.astChildren.l) {
        case Local(name = "<tmp>0", typeFullName = "i32") ::
            (tmpAssign: Call) ::
            ControlStructure(controlStructureType = ControlStructureTypes.MATCH) :: Nil =>
          tmpAssign.methodFullName shouldBe Operators.assignment
          tmpAssign.code shouldBe "<tmp>0 = if c { a } else { b }"

          inside(tmpAssign.argument(2)) { case ifBlock: Block =>
            inside(ifBlock.astChildren.l) {
              case Local(name = "<tmp>1", typeFullName = "i32") ::
                  ControlStructure(controlStructureType = ControlStructureTypes.IF, code = "if c { a } else { b }") ::
                  Identifier(name = "<tmp>1", typeFullName = "i32") :: Nil =>
                succeed
            }
          }
      }
    }

    "have correct then-branch" in {
      cpg.ifBlock.whenTrue.isBlock.astChildren.isCall.code.l shouldBe List("<tmp>1 = a")
    }

    "have correct else-branch" in {
      cpg.ifBlock.whenFalse.isBlock.astChildren.isCall.code.l shouldBe List("<tmp>1 = b")
    }

    "have correct match condition" in {
      inside(cpg.controlStructure.controlStructureTypeExact(ControlStructureTypes.MATCH).condition.l) {
        case Identifier(name = "<tmp>0", typeFullName = "i32") :: Nil =>
          succeed
      }
    }

    "have correct REF edges" in {
      cpg.method.nameExact("main").local.nameExact("<tmp>0").referencingIdentifiers.lineNumber.l shouldBe List(3, 3)
    }
  }

  "match with guards" should {
    val cpg = code("""
        |fn foo(x: (i32, i32)) {
        |  match x {
        |  (n, _) if n > 3 => bar(n),
        |  _ if baz() => qux(),
        |  _ => 0,
        |  };
        |}
        |""".stripMargin)

    "have correct jump target names" in {
      cpg.jumpTarget.sortBy(_.order).name.l shouldBe List("case (n, _) if n > 3", "case _ if baz()", "case _")
    }

    "have correct locals" in {
      inside(cpg.local.sortBy(_.order).l) { case nLocal :: Nil =>
        nLocal.name shouldBe "n"
        nLocal.typeFullName shouldBe "i32"
      }
    }

    "have correct local assignments" in {
      cpg.method.nameExact("foo").block.ast.isCall.isAssignment.sortBy(_.order).code.l shouldBe List("n = x.0")
    }

    "have correct if control structures" in {
      inside(cpg.ifBlock.sortBy(_.lineNumber).l) { case guard1 :: guard2 :: Nil =>
        guard1.code shouldBe "if n > 3"
        guard1.condition.code.l shouldBe List("n > 3")
        guard1.whenTrue.code.l shouldBe List("bar(n)")
        guard1.whenFalse shouldBe empty

        guard2.code shouldBe "if baz()"
        guard2.condition.code.l shouldBe List("baz()")
        guard2.whenTrue.code.l shouldBe List("qux()")
        guard2.whenFalse shouldBe empty
      }
    }
  }

  "match with if-let guard" should {
    val cpg = code("""
        |fn foo(x: (i32, i32)) {
        |  match x {
        |  (n, _) if let Some(y) = bar(n) => sink(y),
        |  _ => 0,
        |  };
        |}
        |""".stripMargin)

    "have correct jump target names" in {
      cpg.jumpTarget.sortBy(_.order).name.l shouldBe List("case (n, _) if let Some(y) = bar(n)", "case _")
    }

    "have correct locals" in {
      cpg.local.sortBy(_.order).name.l shouldBe List("n", "<tmp>0", "y")
    }

    "have correct assignments" in {
      cpg.assignment.sortBy(_.order).code.l shouldBe List("n = x.0", "<tmp>0 = bar(n)", "y = <tmp>0.0")
    }

    "have correct if control structure" in {
      inside(cpg.ifBlock.l) { case ifNode :: Nil =>
        ifNode.code shouldBe "if let Some(y) = bar(n)"
        ifNode.condition.code.l shouldBe List("Some(y)")
        ifNode.whenTrue.code.l shouldBe List("sink(y)")
        ifNode.whenFalse shouldBe empty
      }
    }

    "have correct REF edges" in {
      cpg.local.nameExact("n").referencingIdentifiers.inCall.code.l shouldBe List("n = x.0", "bar(n)")
      cpg.local.nameExact("y").referencingIdentifiers.inCall.code.l shouldBe List("y = <tmp>0.0", "sink(y)")
    }
  }

  "match with an or-pattern case" should {
    val cpg = code("""
        |struct Point { x: i32, y: i32 }
        |
        |fn foo(p: Point) {
        |  match p {
        |  Point { x: 0, y: a } | Point { x: a, y: 0 } => bar(a),
        |  _ => 0,
        |  };
        |}
        |""".stripMargin)

    "have correct locals" in {
      inside(cpg.local.l) { case aLocal :: tmp :: Nil =>
        aLocal.name shouldBe "a"
        aLocal.typeFullName shouldBe "i32"
        tmp.name shouldBe "<tmp>0"
        tmp.typeFullName shouldBe "rust2cpgtest::Point"
      }
    }

    "have correct assignments" in {
      cpg.method.nameExact("foo").block.ast.isCall.isAssignment.code.sorted.l shouldBe
        List("<tmp>0 = p", "a = <tmp>0.x", "a = <tmp>0.y")
    }

    "have correct if control structure" in {
      inside(cpg.ifBlock.l) { case ifNode :: elseIfNode :: Nil =>
        ifNode.condition.code.l shouldBe List("Point { x: 0, y: a }")
        ifNode.whenTrue.isBlock.astChildren.isCall.isAssignment.code.l shouldBe List("a = <tmp>0.y")
        ifNode.whenFalse.l shouldBe List(elseIfNode)

        elseIfNode.condition.code.l shouldBe List("Point { x: a, y: 0 }")
        elseIfNode.whenTrue.isBlock.astChildren.isCall.isAssignment.code.l shouldBe List("a = <tmp>0.x")
        elseIfNode.whenFalse.l shouldBe empty
      }
    }
  }

  "match with a unit variant case" should {
    val cpg = code("""
        |enum E { A(i32), B }
        |use E::*;
        |
        |fn foo(e: E) -> i32 {
        |  match e {
        |    A(x) => x,
        |    B => 0,
        |  }
        |}
        |""".stripMargin)

    "have correct locals" in {
      inside(cpg.method.nameExact("foo").local.sortBy(_.name).l) { case tmpLocal :: xLocal :: Nil =>
        tmpLocal.name shouldBe "<tmp>0"
        tmpLocal.typeFullName shouldBe "i32"

        xLocal.name shouldBe "x"
        xLocal.typeFullName shouldBe "i32"
      }
    }

    "have correct assignments" in {
      cpg.method.nameExact("foo").call.isAssignment.code.l shouldBe
        List("x = (e as rust2cpgtest::E::A).0", "<tmp>0 = x", "<tmp>0 = 0")
    }
  }

  "match with a const case" should {
    val cpg = code("""
        |const MAX: i32 = 10;
        |
        |fn foo(n: i32) -> i32 {
        |  match n {
        |    MAX => 1,
        |    y => y,
        |  }
        |}
        |""".stripMargin)

    "have correct locals" in {
      inside(cpg.method.nameExact("foo").local.sortBy(_.name).l) { case tmpLocal :: yLocal :: Nil =>
        tmpLocal.name shouldBe "<tmp>0"
        tmpLocal.typeFullName shouldBe "i32"

        yLocal.name shouldBe "y"
        yLocal.typeFullName shouldBe "i32"
      }
    }

    "have correct assignments" in {
      cpg.method.nameExact("foo").call.isAssignment.code.l shouldBe List("<tmp>0 = 1", "y = n", "<tmp>0 = y")
    }
  }

  "match with slice pattern case" should {
    val cpg = code("""
        |fn foo(s: &[i32]) -> i32 {
        |  match s {
        |    [] => 0,
        |    [first, ..] => *first,
        |  }
        |}
        |""".stripMargin)

    "have correct locals" in {
      inside(cpg.method.nameExact("foo").local.sortBy(_.name).l) { case tmpLocal :: first :: Nil =>
        tmpLocal.name shouldBe "<tmp>0"
        tmpLocal.typeFullName shouldBe "i32"

        first.name shouldBe "first"
        first.typeFullName shouldBe "&i32"
      }
    }

    "have correct assignments" in {
      cpg.method.nameExact("foo").call.isAssignment.code.l shouldBe List(
        "<tmp>0 = 0",
        "first = s[0]",
        "<tmp>0 = *first"
      )
    }
  }

  "match with range case" should {
    val cpg = code("""
        |fn foo(n: i32) -> i32 {
        |  match n {
        |    1..=5 => 1,
        |    y => y,
        |  }
        |}
        |""".stripMargin)

    "have correct jump targets" in {
      inside(cpg.controlStructure.controlStructureTypeExact(ControlStructureTypes.MATCH).whenTrue.astChildren.l) {
        case (case1: JumpTarget) :: (block1: Block) :: (case2: JumpTarget) :: (block2: Block) :: Nil =>
          case1.name shouldBe "case 1..=5"
          case1.code shouldBe "1..=5"
          inside(block1.astChildren.l) { case (tmpAssignment: Call) :: Nil =>
            tmpAssignment.code shouldBe "<tmp>0 = 1"
          }

          case2.name shouldBe "case y"
          case2.code shouldBe "y"
          inside(block2.astChildren.l) { case (yLocal: Local) :: (assignment: Call) :: (tmpAssignment: Call) :: Nil =>
            yLocal.name shouldBe "y"
            yLocal.typeFullName shouldBe "i32"
            assignment.code shouldBe "y = n"
            tmpAssignment.code shouldBe "<tmp>0 = y"
          }
      }
    }
  }

  "match shadowing previous let" should {
    val cpg = code("""
        |fn foo(opt: Option<i32>) {
        |  let y = 1;
        |  match opt {
        |  Some(y) => bar(y),
        |  _ => bar(y),
        |  };
        |  bar(y);
        |}
        |""".stripMargin)

    "have correct locals" in {
      cpg.local.nameExact("y").lineNumber.l shouldBe List(3, 5)
    }

    "have correct REF edges for each local" in {
      cpg.local.nameExact("y").lineNumber(3).referencingIdentifiers.lineNumber.l shouldBe List(3, 6, 8)
      cpg.local.nameExact("y").lineNumber(5).referencingIdentifiers.lineNumber.l shouldBe List(5, 5)
    }
  }

  "parameter shadowed by match" should {
    val cpg = code("""
        |fn foo(x: (i32, i32)) {
        |  match x {
        |  (x, y) => bar(x, y),
        |  };
        |}
        |""".stripMargin)

    "have correct assignments" in {
      cpg.assignment.sortBy(_.order).code.l shouldBe List("<tmp>0 = x", "x = <tmp>0.0", "y = <tmp>0.1")
    }

    "have correct REF edges for the parameter" in {
      cpg.method.nameExact("foo").parameter.referencingIdentifiers.inCall.code.l shouldBe List("<tmp>0 = x")
    }

    "have correct REF edges for each local" in {
      cpg.local.nameExact("x").referencingIdentifiers.inCall.code.l shouldBe List("x = <tmp>0.0", "bar(x, y)")
      cpg.local.nameExact("y").referencingIdentifiers.inCall.code.l shouldBe List("y = <tmp>0.1", "bar(x, y)")
    }
  }

}
