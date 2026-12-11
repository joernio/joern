package io.joern.pysrc2cpg.cpg

import io.joern.x2cpg.frontendspecific.pysrc2cpg.Constants
import io.shiftleft.codepropertygraph.generated.ModifierTypes
import io.shiftleft.codepropertygraph.generated.nodes.Call
import io.shiftleft.semanticcpg.language.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import io.joern.pysrc2cpg.testfixtures.PySrc2CpgFixture

class FunctionDefCpgTests extends PySrc2CpgFixture with Matchers {
  "normal argument function" should {
    val cpg = code(
      """def func(a, b):
        |  pass
        |""".stripMargin,
      "test.py"
    )

    "test method node properties" in {
      val methodNode = cpg.method.fullName("test.py:<module>.func").head
      methodNode.name shouldBe "func"
      methodNode.fullName shouldBe "test.py:<module>.func"
      methodNode.filename shouldBe "test.py"
      methodNode.isExternal shouldBe false
      methodNode.lineNumber shouldBe Some(1)
      methodNode.columnNumber shouldBe Some(1)
      methodNode.lineNumberEnd shouldBe Some(2)
      methodNode.columnNumberEnd shouldBe Some(6)
    }

    "test method modifier" in {
      cpg.method.fullName("test.py:<module>.func").isVirtual.nonEmpty shouldBe true
    }

    "test method parameter nodes" in {
      val parameter1 = cpg.method.fullName("test.py:<module>.func").parameter.order(1).head
      parameter1.name shouldBe "a"
      parameter1.index shouldBe 1
      parameter1.typeFullName shouldBe Constants.ANY

      val parameter2 = cpg.method.fullName("test.py:<module>.func").parameter.order(2).head
      parameter2.name shouldBe "b"
      parameter2.index shouldBe 2
      parameter2.typeFullName shouldBe Constants.ANY
    }

    "test method return node" in {
      cpg.method.fullName("test.py:<module>.func").methodReturn.code.head shouldBe "RET"
      cpg.method.fullName("test.py:<module>.func").methodReturn.typeFullName.head shouldBe Constants.ANY
    }

    "test method body" in {
      val topLevelExprs = cpg.method.fullName("test.py:<module>.func").topLevelExpressions.l
      topLevelExprs.size shouldBe 1
      topLevelExprs.isCall.head.code shouldBe "pass"
      topLevelExprs.isCall.head.methodFullName shouldBe "<operator>.pass"
    }

    "test function method ref" in {
      cpg.methodRefWithName("func").referencedMethod.fullName.head shouldBe
        "test.py:<module>.func"
    }

    "test assignment of method ref to local variable" in {
      val assignNode = cpg.methodRefWithName("func").astParent.isCall.head
      assignNode.code shouldBe "func = def func(...)"
    }

    "test existence of local variable in module function" in {
      cpg.method.fullName("test.py:<module>").local.name.l should contain("func")
    }

    "test corresponding type, typeDecl and binding" in {
      val bindingTypeDecl =
        cpg.method.fullName("test.py:<module>.func").referencingBinding.bindingTypeDecl.head

      bindingTypeDecl.name shouldBe "func"
      bindingTypeDecl.fullName shouldBe "test.py:<module>.func"
      bindingTypeDecl.filename shouldBe "test.py"
      bindingTypeDecl.lineNumber shouldBe Some(1)
      bindingTypeDecl.columnNumber shouldBe Some(1)

      bindingTypeDecl.referencingType.name.head shouldBe "func"
      bindingTypeDecl.referencingType.fullName.head shouldBe "test.py:<module>.func"
    }
  }

  "positional argument function" should {
    val cpg = code(
      """def func(a, b, /):
        |  pass
        |""".stripMargin,
      "test.py"
    )

    "test method parameter nodes" in {
      val parameter1 = cpg.method.fullName("test.py:<module>.func").parameter.order(1).head
      parameter1.name shouldBe "a"
      parameter1.index shouldBe 1
      parameter1.typeFullName shouldBe Constants.ANY

      val parameter2 = cpg.method.fullName("test.py:<module>.func").parameter.order(2).head
      parameter2.name shouldBe "b"
      parameter2.index shouldBe 2
      parameter2.typeFullName shouldBe Constants.ANY
    }
  }

  "mixed argument function" should {
    val cpg = code(
      """def func(a, b, /, c):
        |  pass
        |""".stripMargin,
      "test.py"
    )

    "test method parameter nodes" in {
      val parameter1 = cpg.method.fullName("test.py:<module>.func").parameter.order(1).head
      parameter1.name shouldBe "a"
      parameter1.index shouldBe 1
      parameter1.typeFullName shouldBe Constants.ANY

      val parameter2 = cpg.method.fullName("test.py:<module>.func").parameter.order(2).head
      parameter2.name shouldBe "b"
      parameter2.index shouldBe 2
      parameter2.typeFullName shouldBe Constants.ANY

      val parameter3 = cpg.method.fullName("test.py:<module>.func").parameter.order(3).head
      parameter3.name shouldBe "c"
      parameter3.index shouldBe 3
      parameter3.typeFullName shouldBe Constants.ANY
    }
  }

  "decorated function" should {
    val cpg = code("""@abc(arg)
        |@staticmethod
        |def func():
        |  pass
        |""".stripMargin)

    "test decorator wrapping of method reference" in {
      val (staticMethod: Call) :: Nil = cpg.methodRefWithName("func").astParent.l: @unchecked
      staticMethod.code shouldBe "staticmethod(def func(...))"
      staticMethod.name shouldBe "staticmethod"
      val (abc: Call) :: Nil = staticMethod.start.astParent.l: @unchecked
      abc.code shouldBe "abc(arg)(staticmethod(def func(...)))"
      abc.name shouldBe ""
      val (assign: Call) :: Nil = abc.start.astParent.l: @unchecked
      assign.code shouldBe "func = abc(arg)(staticmethod(def func(...)))"
    }

  }

  "type hinted function" should {
    val cpg = code("""
        |from typing import List, Optional
        |
        |def func1(a: int, b: int) -> float:
        |  return a / b
        |
        |def func2(a: Optional[str] = None) -> List[Union[str | None]]:
        |    return [a]
        |
        |def func3(x : abc.Def):
        |   return 1.0
        |
        |""".stripMargin)

    "test parameter hint of method definition using built-in types" in {
      cpg.method
        .name("func1")
        .parameter
        .typeFullName
        .dedup
        .l shouldBe Seq("__builtin.int")
    }

    "test parameter hint of method definition using types from 'typing'" in {
      cpg.method
        .name("func2")
        .parameter
        .typeFullName
        .dedup
        .l shouldBe Seq("typing.Optional")
    }

    "test return hint of method definition using built-in types" in {
      cpg.method
        .name("func1")
        .methodReturn
        .typeFullName
        .dedup
        .l shouldBe Seq("__builtin.float")
    }

    "test a return hint of method definition using types from 'typing'" in {
      cpg.method
        .name("func2")
        .methodReturn
        .typeFullName
        .dedup
        .l shouldBe Seq("typing.List")
    }

    "test parameter hint of the form abc.def" in {
      cpg.method
        .name("func3")
        .parameter
        .typeFullName
        .dedup
        .l shouldBe Seq("abc.Def")
    }
  }

  "function with default argument expressions" should {
    val cpg = code(
      """def get_user():
        |  return "u"
        |
        |def helper():
        |  return 1
        |
        |def f(user=get_user()):
        |  return user
        |
        |def g(*, a=helper()):
        |  return a
        |
        |def k(b=lambda: helper()):
        |  return b
        |
        |class C:
        |  def __init__(self, host=helper()):
        |    self.host = host
        |""".stripMargin,
      "test.py"
    )

    "convert positional and keyword-only defaults in the enclosing scopes" in {
      val defaultCalls = cpg.call
        .name("get_user|helper")
        .map(call => (call.code, call.lineNumber, call.method.fullName))
        .l

      defaultCalls should contain(("get_user()", Some(7), "test.py:<module>"))
      defaultCalls should contain(("helper()", Some(10), "test.py:<module>"))
      defaultCalls should contain(("helper()", Some(17), "test.py:<module>.C.<body>"))

      val defaultIdentifiers = cpg.identifier
        .name("get_user|helper")
        .map(identifier => (identifier.name, identifier.lineNumber, identifier.method.fullName))
        .l

      defaultIdentifiers should contain(("get_user", Some(7), "test.py:<module>"))
      defaultIdentifiers should contain(("helper", Some(10), "test.py:<module>"))
      defaultIdentifiers should contain(("helper", Some(17), "test.py:<module>.C.<body>"))
    }

    "convert a lambda default and its body" in {
      inside(cpg.method.filter(_.name.startsWith("<lambda>")).l) { case List(lambdaMethod) =>
        lambdaMethod.lineNumber shouldBe Some(13)
        inside(lambdaMethod.call.name("helper").l) { case List(call) =>
          call.code shouldBe "helper()"
          call.lineNumber shouldBe Some(13)
        }
      }
    }

    "include default expressions in parameter code" in {
      cpg.method.name("f").parameter.name("user").code.head shouldBe "user=get_user()"
      cpg.method.name("g").parameter.name("a").code.head shouldBe "a=helper()"
      cpg.method.name("k").parameter.name("b").code.head shouldBe "b=lambda: helper()"
      cpg.method.name("__init__").parameter.name("host").code.head shouldBe "host=helper()"
    }

    "keep parameter code without defaults unchanged" in {
      cpg.method.name("__init__").parameter.name("self").code.head shouldBe "self"
    }

    "preserve class method members" in {
      cpg.typeDecl.name("C").member.name("__init__").nonEmpty shouldBe true
      cpg.typeDecl.name("C<meta>").member.name("__init__").nonEmpty shouldBe true
    }
  }

  "function default lowering ast placement" should {
    val cpg = code(
      """def helper():
        |  return 1
        |
        |def f(user=helper()):
        |  return user
        |""".stripMargin,
      "test.py"
    )

    "emit default expressions before the function assignment in a block" in {
      inside(cpg.method.fullName("test.py:<module>").topLevelExpressions.isBlock.l) { case List(block) =>
        inside(block.astChildren.l) { case List(defaultExpression, assignment) =>
          defaultExpression.code shouldBe "helper()"
          defaultExpression.lineNumber shouldBe Some(4)
          assignment.code shouldBe "f = def f(...)"
        }
      }
    }
  }

  "decorated function with defaults" should {
    val cpg = code(
      """def deco_factory(name):
        |  def deco(fn):
        |    return fn
        |  return deco
        |
        |def pos_default():
        |  return 1
        |
        |def kw_default():
        |  return 2
        |
        |@deco_factory("top")
        |@deco_factory("bottom")
        |def f(pos=pos_default(), *, kw=kw_default()):
        |  return pos, kw
        |""".stripMargin,
      "test.py"
    )

    "emit decorator expression evaluations before positional and keyword-only defaults" in {
      inside(cpg.method.fullName("test.py:<module>").topLevelExpressions.isBlock.l) { case List(block) =>
        inside(block.astChildren.l) {
          case List(
                topDecoratorEvaluation,
                bottomDecoratorEvaluation,
                positionalDefault,
                keywordOnlyDefault,
                functionAssignment
              ) =>
            topDecoratorEvaluation.code shouldBe "tmp0 = deco_factory(\"top\")"
            bottomDecoratorEvaluation.code shouldBe "tmp1 = deco_factory(\"bottom\")"
            positionalDefault.code shouldBe "pos_default()"
            keywordOnlyDefault.code shouldBe "kw_default()"
            functionAssignment.code shouldBe "f = tmp0(tmp1(def f(...)))"
        }
      }
    }
  }

  "positional-only function with defaults" should {
    val cpg = code(
      """def pos_default():
        |  return 1
        |
        |def other_default():
        |  return 2
        |
        |def f(first, second=pos_default(), /, third=other_default()):
        |  return first, second, third
        |""".stripMargin,
      "test.py"
    )

    "align positional defaults with the parameter tail" in {
      cpg.method.name("f").parameter.name("first").code.head shouldBe "first"
      cpg.method.name("f").parameter.name("second").code.head shouldBe "second=pos_default()"
      cpg.method.name("f").parameter.name("third").code.head shouldBe "third=other_default()"
    }

    "emit positional defaults before the function assignment" in {
      inside(cpg.method.fullName("test.py:<module>").topLevelExpressions.isBlock.l) { case List(block) =>
        inside(block.astChildren.l) { case List(firstDefault, secondDefault, assignment) =>
          firstDefault.code shouldBe "pos_default()"
          secondDefault.code shouldBe "other_default()"
          assignment.code shouldBe "f = def f(...)"
        }
      }
    }
  }

  "async function with defaults" should {
    val cpg = code(
      """def get_user():
        |  return "u"
        |
        |async def f(user=get_user()):
        |  return user
        |""".stripMargin,
      "test.py"
    )

    "convert the default in the enclosing module method" in {
      inside(cpg.call.name("get_user").l) { case List(call) =>
        call.code shouldBe "get_user()"
        call.lineNumber shouldBe Some(4)
        call.method.fullName shouldBe "test.py:<module>"
      }
    }

    "include the default in the parameter code" in {
      cpg.method.name("f").parameter.name("user").code.head shouldBe "user=get_user()"
    }
  }

  "lambda with default argument expressions" should {
    val cpg = code(
      """def helper():
        |  return 1
        |
        |cb = lambda inner=helper(): inner
        |""".stripMargin,
      "test.py"
    )

    "convert the default in the enclosing module method" in {
      inside(cpg.call.name("helper").l) { case List(call) =>
        call.code shouldBe "helper()"
        call.lineNumber shouldBe Some(4)
        call.method.fullName shouldBe "test.py:<module>"
      }
    }

    "include the default in the lambda parameter code" in {
      inside(cpg.method.filter(_.name.startsWith("<lambda>")).l) { case List(lambdaMethod) =>
        lambdaMethod.parameter.name("inner").code.head shouldBe "inner=helper()"
      }
    }
  }

  "module function" should {
    val cpg = code("""
        |""".stripMargin)
    "test existence of MODULE modifier on module method node" in {
      cpg.method
        .name("<module>")
        .modifier
        .modifierType(ModifierTypes.MODULE)
        .nonEmpty shouldBe true
    }
  }
}
