package io.joern.c2cpg.passes.ast

import io.joern.c2cpg.astcreation.Defines
import io.joern.c2cpg.parser.FileDefaults
import io.joern.c2cpg.testfixtures.C2CpgSuite
import io.shiftleft.codepropertygraph.generated.Operators
import io.shiftleft.codepropertygraph.generated.nodes.{Block, Call}
import io.shiftleft.semanticcpg.language.*

class SehStatementTests extends C2CpgSuite {

  for (
    (extension, callOperator) <- List(
      FileDefaults.CExt   -> Defines.OperatorPointerCall,
      FileDefaults.CppExt -> Defines.OperatorCall
    )
  ) {
    s"Structured exception handling in a $extension file" should {

      "have a try with a catch for __except" in {
        val cpg = code(
          """int filter(int code, void *info);
            |int copy(char *from) {
            |  int status = 0;
            |  __try {
            |    status = read(from);
            |  }
            |  __except (filter(GetExceptionCode(), GetExceptionInformation())) {
            |    status = fail(from);
            |  }
            |  return status;
            |}
            |""".stripMargin,
          s"file$extension"
        )
        inside(cpg.controlStructure.l) { case List(tryNode, catchNode) =>
          tryNode.isTry.lineNumber.l shouldBe List(4)
          catchNode.isCatch.lineNumber.l shouldBe List(7)
          catchNode.code shouldBe "__except"

          val List(tryBody) = tryNode.tryBodyOut.l
          tryBody.ast.isCall.nameNot(Operators.assignment).code.l shouldBe List("read(from)")
          tryNode.catchBodyOut.l shouldBe List(catchNode)
          tryNode.finallyBodyOut.l shouldBe List.empty

          inside(catchNode.astChildren.l) { case List(filter: Call, handler: Block) =>
            filter.code shouldBe "filter(GetExceptionCode(), GetExceptionInformation())"
            filter.ast.isCall.name.l shouldBe List("filter", "GetExceptionCode", "GetExceptionInformation")
            handler.ast.isCall.nameNot(Operators.assignment).code.l shouldBe List("fail(from)")
          }
        }
        cpg.method.name("copy").ast.isReturn.lineNumber.l shouldBe List(10)
      }

      "have a try with a finally for __finally" in {
        val cpg = code(
          """void locked(int *lock) {
            |  __try {
            |    work();
            |  } __finally {
            |    release(lock);
            |  }
            |}
            |""".stripMargin,
          s"file$extension"
        )
        inside(cpg.controlStructure.l) { case List(tryNode, finallyNode) =>
          tryNode.isTry.tryBodyOut.ast.isCall.code.l shouldBe List("work()")
          tryNode.catchBodyOut.l shouldBe List.empty
          tryNode.finallyBodyOut.l shouldBe List(finallyNode)
          finallyNode.isFinally.code.l shouldBe List("__finally")
          finallyNode.astChildren.isBlock.ast.isCall.code.l shouldBe List("release(lock)")
        }
      }

      "nest" in {
        val cpg = code(
          """void nested() {
            |  __try {
            |    __try {
            |      inner();
            |    } __finally {
            |      cleanup();
            |    }
            |  } __except (1) {
            |    __try {
            |      report();
            |    } __except (1) {
            |    }
            |  }
            |}
            |""".stripMargin,
          s"file$extension"
        )
        cpg.controlStructure.isTry.lineNumber.l shouldBe List(2, 3, 9)
        cpg.controlStructure.isCatch.lineNumber.l shouldBe List(8, 11)
        cpg.controlStructure.isFinally.lineNumber.l shouldBe List(5)
        cpg.call.name("inner").inAst.isControlStructure.isTry.lineNumber.toSet shouldBe Set(2, 3)
        cpg.call.name("report").inAst.isControlStructure.isCatch.lineNumber.toSet shouldBe Set(8)
      }

      "be the branch of an if without braces" in {
        val cpg = code(
          """void branch(int user) {
            |  if (user)
            |    __try {
            |      probe();
            |    } __except (1) {
            |      fail();
            |    }
            |  else
            |    direct();
            |  after();
            |}
            |""".stripMargin,
          s"file$extension"
        )
        val List(ifNode) = cpg.controlStructure.isIf.l
        ifNode.whenTrue.ast.isCall.name.l shouldBe List("probe", "fail")
        ifNode.whenFalse.ast.isCall.name.l shouldBe List("direct")
        cpg.call.name("after").inAst.isControlStructure.l shouldBe List.empty
      }

      "resolve variables and types inside and outside of the statement" in {
        val cpg = code(
          """struct Request { unsigned int length; };
            |void resolve(struct Request *request) {
            |  __try {
            |    unsigned int size = request->length;
            |    use(size);
            |  } __except (check(request)) {
            |    drop(request);
            |  }
            |}
            |""".stripMargin,
          s"file$extension"
        )
        cpg.call.name("use").argument.isIdentifier.typeFullName.l shouldBe List("unsigned int")
        cpg.call.name("use").argument.isIdentifier.refsTo.l shouldBe cpg.local.name("size").l
        cpg.call.name("check", "drop").argument.isIdentifier.typeFullName.l shouldBe List("Request*", "Request*")
        cpg.call.name("check", "drop").argument.isIdentifier.refsTo.dedup.l shouldBe cpg.parameter.name("request").l
        cpg.local.name.l shouldBe List("size")
      }

      "resolve an ambiguous filter" in {
        val cpg = code(
          """typedef int code_t;
            |int accept(int code);
            |void ambiguous(int code) {
            |  __try { work(); } __except ((accept)(code)) { }
            |  __try { work(); } __except ((code_t)(code)) { }
            |}
            |""".stripMargin,
          s"file$extension"
        )
        inside(cpg.controlStructure.isCatch.astChildren.order(1).isCall.l) { case List(call, cast) =>
          call.code shouldBe "(accept)(code)"
          call.name shouldBe callOperator
          cast.code shouldBe "(code_t)(code)"
          cast.name shouldBe Operators.cast
        }
      }

      "keep the body if no handler follows" in {
        val cpg = code(
          """void incomplete() {
            |  __try {
            |    work();
            |  }
            |  after();
            |}
            |""".stripMargin,
          s"file$extension"
        )
        inside(cpg.controlStructure.l) { case List(tryNode) =>
          tryNode.isTry.ast.isCall.name.l shouldBe List("work")
        }
        cpg.call.name.l shouldBe List("work", "after")
      }

      "keep the body and the handler if the filter is not valid" in {
        val cpg = code(
          """void invalid() {
            |  __try {
            |    work();
            |  } __except () {
            |    fail();
            |  }
            |  after();
            |}
            |""".stripMargin,
          s"file$extension"
        )
        cpg.controlStructure.isTry.tryBodyOut.ast.isCall.name.l shouldBe List("work")
        cpg.controlStructure.isCatch.ast.isCall.name.l shouldBe List("fail")
        cpg.method.name("invalid").call.name.l should contain theSameElementsAs List("work", "fail", "after")
      }

      "keep the body if the handler cannot be parsed" in {
        val cpg = code(
          """void unknownMacro() {
            |  __try {
            |    work();
            |  } __except FILTER {
            |    fail();
            |  }
            |}
            |""".stripMargin,
          s"file$extension"
        )
        inside(cpg.controlStructure.l) { case List(tryNode) =>
          tryNode.isTry.ast.isCall.name.l shouldBe List("work")
        }
      }

      "keep the statement if the file ends in the handler before inactive code" in {
        val cpg = code(
          """void before() { first(); }
            |void unclosed() {
            |  __try {
            |    work();
            |  } __except (1) {
            |#ifdef UNDEFINED
            |    fail();
            |  }
            |}
            |#endif
            |""".stripMargin,
          s"file$extension"
        )
        cpg.method.name("before").ast.isCall.name.l shouldBe List("first")
        cpg.controlStructure.isTry.tryBodyOut.ast.isCall.name.l shouldBe List("work")
        cpg.controlStructure.isCatch.code.l shouldBe List("__except")
      }

      "keep the body if the file ends in the filter" in {
        val cpg = code(
          """void unclosed() {
            |  __try {
            |    work();
            |  } __except (filter(
            |""".stripMargin,
          s"file$extension"
        )
        cpg.controlStructure.isTry.tryBodyOut.ast.isCall.name.l shouldBe List("work")
        cpg.controlStructure.isCatch.l shouldBe List.empty
      }

      "keep the call of a macro that is the body of the handler" in {
        val cpg = code(
          """#define FAIL(status) { fail(status); }
            |void macroBody() {
            |  __try {
            |    work();
            |  } __except (1) FAIL(2)
            |}
            |""".stripMargin,
          s"file$extension"
        )
        cpg.controlStructure.isCatch.ast.isCall.code.l shouldBe List("FAIL(2)", "fail(2)")
      }

      "not take other uses of the names for a statement" in {
        val cpg = code(
          """void other(int __try) {
            |  int __finally = __try;
            |  { use(__finally); }
            |}
            |""".stripMargin,
          s"file$extension"
        )
        cpg.controlStructure.l shouldBe List.empty
        cpg.local.name.l shouldBe List("__finally")
        cpg.call.name("use").argument.code.l shouldBe List("__finally")
      }
    }
  }

  "a C++ try in the place of a __try macro" in {
    val cpg = code(
      """#define __try try
        |#define __except(filter) catch (...)
        |void portable() {
        |  __try {
        |    work();
        |  } __except (1) {
        |    fail();
        |  }
        |}
        |""".stripMargin,
      "file.cpp"
    )
    cpg.controlStructure.isTry.tryBodyOut.ast.isCall.name("work").code.l shouldBe List("work()")
    cpg.controlStructure.isCatch.code.l shouldBe List("catch")
  }
}
