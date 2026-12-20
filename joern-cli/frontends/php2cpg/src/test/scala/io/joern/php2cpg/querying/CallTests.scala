package io.joern.php2cpg.querying

import io.joern.php2cpg.astcreation.AstCreator.NameConstants
import io.joern.php2cpg.testfixtures.PhpCode2CpgFixture
import io.joern.php2cpg.parser.Domain
import io.joern.x2cpg.Defines
import io.shiftleft.codepropertygraph.generated.{DispatchTypes, Operators}
import io.shiftleft.codepropertygraph.generated.nodes.{Call, FieldIdentifier, Identifier, Literal}
import io.shiftleft.semanticcpg.language.*

class CallTests extends PhpCode2CpgFixture {

  "variable call arguments with names matching methods should not have a methodref" in {
    val cpg = code("""<?php
      |$a = file("ABC");
      |$file = $a->contents();
      |foo($file);
      |""".stripMargin)

    val fileCall = cpg.call.nameExact("file").head
    fileCall.code shouldBe "file(\"ABC\")"
    fileCall.dispatchType shouldBe DispatchTypes.STATIC_DISPATCH
    inside(fileCall.astChildren.l) { case (arg: Literal) :: Nil =>
      arg.code shouldBe "\"ABC\""
      arg.argumentIndex shouldBe 1
    }

    val contentsCall = cpg.call.nameExact("contents").head
    contentsCall.code shouldBe "$a->contents()"
    contentsCall.dispatchType shouldBe DispatchTypes.DYNAMIC_DISPATCH
    inside(contentsCall.astChildren.l) { case (receiver: Identifier) :: Nil =>
      receiver.name shouldBe "a"
      receiver.code shouldBe "$a"
      receiver.argumentIndex shouldBe 0
    }

    val fooCall = cpg.call.name("foo").head
    fooCall.name shouldBe "foo"
    fooCall.dispatchType shouldBe DispatchTypes.STATIC_DISPATCH
    inside(cpg.call.name("foo").argument.l) { case List(fileArg: Identifier) =>
      fileArg.name shouldBe "file"
    }
  }

  "halt_compiler calls should be created correctly" in {
    val cpg = code("""<?php
        |__halt_compiler();
        |""".stripMargin)

    inside(cpg.call.l) { case List(haltCompiler) =>
      haltCompiler.name shouldBe NameConstants.HaltCompiler
      haltCompiler.methodFullName shouldBe NameConstants.HaltCompiler
      haltCompiler.code shouldBe s"${NameConstants.HaltCompiler}()"
      haltCompiler.lineNumber shouldBe Some(2)
      haltCompiler.astChildren.size shouldBe 0
    }
  }

  "inline HTML should be represented as an echo statement" in {
    val cpg = code("TEST CODE PLEASE IGNORE")

    inside(cpg.call.name(".*echo").l) { case List(echoCall) =>
      echoCall.name shouldBe "echo"
      echoCall.argument.code.l shouldBe List("\"TEST CODE PLEASE IGNORE\"")
    }
  }

  "function calls with simple names should be correct" in {
    val cpg = code("""<?php
        |foo($x);
        |""".stripMargin)

    inside(cpg.call.l) { case List(fooCall) =>
      fooCall.name shouldBe "foo"
      fooCall.methodFullName shouldBe s"foo"
      fooCall.signature shouldBe ""
      fooCall.receiver.isEmpty shouldBe true
      fooCall.dispatchType shouldBe DispatchTypes.STATIC_DISPATCH
      fooCall.lineNumber shouldBe Some(2)
      fooCall.code shouldBe "foo($x)"

      inside(fooCall.argument.l) { case List(xArg: Identifier) =>
        xArg.name shouldBe "x"
        xArg.code shouldBe "$x"
      }
    }
  }

  "static method calls with simple names" should {
    val cpg = code("""<?php
        |Foo::foo($x);
        |""".stripMargin)

    "have the correct method node defined" in {
      inside(cpg.call.l) { case List(fooCall) =>
        fooCall.name shouldBe "foo"
        fooCall.methodFullName shouldBe s"Foo.foo"
        fooCall.receiver.isEmpty shouldBe true
        fooCall.dispatchType shouldBe DispatchTypes.STATIC_DISPATCH
        fooCall.lineNumber shouldBe Some(2)
        fooCall.code shouldBe "Foo::foo($x)"
      }
    }

    "have the correct arguments" in {
      inside(cpg.call.argument.l) { case List(xArg: Identifier) =>
        xArg.name shouldBe "x"
        xArg.code shouldBe "$x"
      }
    }

    "have the correct child nodes" in {
      inside(cpg.call.astChildren.l) { case List(arg: Identifier) =>
        arg.name shouldBe "x"
      }
    }

    "not create an identifier for the class target" in {
      inside(cpg.identifier.l) { case List(xArg) =>
        xArg.name shouldBe "x"
      }
    }
  }

  /* This possibly should exist in NamespaceTests.scala */
  "static method calls that refer to self" should {
    val cpg = code("""
        |<?php
        |class ClassA {
        |   function foo($x) {
        |     return self::bar($x);
        |   }
        |   static function bar($param) {
        |     return 0;
        |   }
        |}
        |""".stripMargin)

    "resolve the correct method full name" in {
      val List(barCall) = cpg.call("bar").take(1).l
      barCall.name shouldBe "bar"
      barCall.methodFullName shouldBe s"ClassA.bar"
      barCall.receiver.isEmpty shouldBe true
      barCall.dispatchType shouldBe DispatchTypes.STATIC_DISPATCH
      barCall.code shouldBe "self::bar($x)"
      barCall.staticReceiver shouldBe Some("ClassA")
    }
  }

  "calls to self from an instance method" should {
    val cpg = code("""<?php
        |class BaseClass {
        |  static function inheritedMethod() {}
        |}
        |class ClassA extends BaseClass {
        |  function foo($x) {
        |    self::baz($x);
        |    self::staticMethod($x);
        |    self::inheritedMethod();
        |  }
        |  function baz($x) {}
        |  static function staticMethod($x) {}
        |}
        |""".stripMargin)

    "pass `$this` as argument 0 to an instance method without changing dispatch" in {
      val List(call) = cpg.call.codeExact("self::baz($x)").l
      call.methodFullName shouldBe "ClassA.baz"
      call.dispatchType shouldBe DispatchTypes.STATIC_DISPATCH
      call.staticReceiver shouldBe Some("ClassA")
      call.callee.fullName.l shouldBe List("ClassA.baz")
      inside(call.receiver.l) { case List(receiver: Identifier) =>
        receiver.code shouldBe "$this"
        receiver.refsTo.l shouldBe cpg.method.fullNameExact("ClassA.foo").parameter.index(0).l
        call.argument(0) shouldBe receiver
      }
      call.argument(1).code shouldBe "$x"
    }

    "leave declared and inherited static methods receiver-less" in {
      val List(call) = cpg.call.codeExact("self::staticMethod($x)").l
      call.methodFullName shouldBe "ClassA.staticMethod"
      call.dispatchType shouldBe DispatchTypes.STATIC_DISPATCH
      call.receiver.l shouldBe Nil
      call.argumentOption(0) shouldBe None
      call.argument(1).code shouldBe "$x"
      cpg.call.codeExact("self::inheritedMethod()").receiver.l shouldBe Nil
    }
  }

  "calls to parent inside a closure in an instance method" should {
    val cpg = code("""<?php
        |class BaseClass {
        |  function foo() {}
        |}
        |class SubClass extends BaseClass {
        |  function instanceCaller() {
        |    $closure = function() {
        |      parent::foo();
        |    };
        |    $staticClosure = static function() {
        |      parent::foo();
        |    };
        |  }
        |}
        |""".stripMargin)

    "capture `$this` and pass it as argument 0" in {
      val closureMethod = cpg.method.fullNameExact("SubClass.instanceCaller.<lambda>0").loneElement
      val List(call)    = closureMethod.call.codeExact("parent::foo()").l
      inside(call.receiver.l) { case List(receiver: Identifier) =>
        receiver.refsTo.l shouldBe closureMethod.local.nameExact(NameConstants.This).l
        call.argument(0) shouldBe receiver
      }
      closureMethod.local.nameExact(NameConstants.This).loneElement.closureBindingId shouldBe Some(
        "SubClass.instanceCaller.<lambda>0:this"
      )
    }

    "not capture `$this` in a static closure" in {
      val closureMethod = cpg.method.fullNameExact("SubClass.instanceCaller.<lambda>1").loneElement
      val List(call)    = closureMethod.call.codeExact("parent::foo()").l
      call.receiver.l shouldBe Nil
      call.argumentOption(0) shouldBe None
      closureMethod.local.nameExact(NameConstants.This).l shouldBe Nil
    }
  }

  "calls to self in traits and anonymous classes" should {
    val cpg = code("""<?php
        |trait Helper {
        |  function callSelf() {
        |    self::helper();
        |  }
        |  function helper() {}
        |}
        |class Factory {
        |  function make() {
        |    new class {
        |      function callSelf() {
        |        self::helper();
        |      }
        |      function helper() {}
        |    };
        |  }
        |}
        |""".stripMargin)

    "pass `$this` in a trait method" in {
      val method     = cpg.method.fullNameExact("Helper.callSelf").loneElement
      val List(call) = method.call.codeExact("self::helper()").l
      call.methodFullName shouldBe "Helper.helper"
      call.staticReceiver shouldBe Some("Helper")
      inside(call.receiver.l) { case List(receiver: Identifier) =>
        receiver.refsTo.l shouldBe method.parameter.index(0).l
        call.argument(0) shouldBe receiver
      }
    }

    "pass `$this` in an anonymous class method" in {
      val method     = cpg.method.fullNameExact("Factory.make.anon-class-0.callSelf").loneElement
      val List(call) = method.call.codeExact("self::helper()").l
      call.methodFullName shouldBe "Factory.make.anon-class-0.helper"
      call.staticReceiver shouldBe Some("Factory.make.anon-class-0")
      inside(call.receiver.l) { case List(receiver: Identifier) =>
        receiver.refsTo.l shouldBe method.parameter.index(0).l
        call.argument(0) shouldBe receiver
      }
    }
  }

  "static calls to instance methods from static methods" in {
    val cpg = code("""<?php
        |class ClassA {
        |  static function caller() {
        |    self::instanceMethod();
        |  }
        |  function instanceMethod() {}
        |}
        |""".stripMargin)

    val List(call) = cpg.call.codeExact("self::instanceMethod()").l
    call.methodFullName shouldBe "ClassA.instanceMethod"
    call.receiver.l shouldBe Nil
    call.argumentOption(0) shouldBe None
  }

  "static method calls that refer to parent" should {
    val cpg = code("""<?php
        |class BaseClass {
        |  function __construct() {}
        |  function foo() {}
        |}
        |class SubClass extends BaseClass {
        |  function __construct() {
        |    parent::__construct();
        |  }
        |  function bar() {
        |    parent::foo();
        |  }
        |}
        |""".stripMargin)

    "resolve the constructor call to the parent class" in {
      val List(call) = cpg.call.codeExact("parent::__construct()").l
      call.name shouldBe "__construct"
      call.methodFullName shouldBe "BaseClass.__construct"
      call.dispatchType shouldBe DispatchTypes.STATIC_DISPATCH
      call.staticReceiver shouldBe Some("BaseClass")
      call.callee.fullName.l shouldBe List("BaseClass.__construct")
    }

    "pass `$this` as argument 0 to the parent constructor" in {
      val List(call) = cpg.call.codeExact("parent::__construct()").l
      call.receiver.code.l shouldBe List("$this")
      call.argument(0).code shouldBe "$this"
    }

    "resolve a regular method call to the parent class" in {
      val List(call) = cpg.call.codeExact("parent::foo()").l
      call.methodFullName shouldBe "BaseClass.foo"
      call.staticReceiver shouldBe Some("BaseClass")
    }

    "have `$this` as receiver" in {
      val List(call) = cpg.call.codeExact("parent::foo()").l
      call.receiver.code.l shouldBe List("$this")
      call.argument(0).code shouldBe "$this"
      call.dispatchType shouldBe DispatchTypes.STATIC_DISPATCH
    }
  }

  "static method calls that refer to parent with the classes in separate files" should {
    val cpg = code(
      """<?php
        |class BaseClass {
        |  function foo() {}
        |  static function staticMethod() {}
        |}
        |""".stripMargin,
      fileName = "BaseClass.php"
    ).moreCode(
      """<?php
        |class SubClass extends BaseClass {
        |  function bar() {
        |    parent::foo();
        |    parent::staticMethod();
        |  }
        |}
        |""".stripMargin,
      fileName = "SubClass.php"
    )

    "resolve to the method of the parent class in the other file" in {
      val List(call) = cpg.call.codeExact("parent::foo()").l
      call.methodFullName shouldBe "BaseClass.foo"
      call.staticReceiver shouldBe Some("BaseClass")
      call.callee.fullName.l shouldBe List("BaseClass.foo")
      call.callee.file.name.l shouldBe List("BaseClass.php")
      cpg.typeDecl.name("SubClass").inheritsFromTypeFullName.l shouldBe List("BaseClass")
    }

    "only pass a receiver to the instance method" in {
      cpg.call.codeExact("parent::foo()").argument(0).code.l shouldBe List("$this")
      val List(call) = cpg.call.codeExact("parent::staticMethod()").l
      call.receiver.l shouldBe Nil
      call.argumentOption(0) shouldBe None
    }
  }

  "static method calls that refer to parent with an imported parent class in a separate file" should {
    val cpg = code(
      """<?php
        |namespace Lib;
        |class BaseClass {
        |  function foo() {}
        |}
        |""".stripMargin,
      fileName = "BaseClass.php"
    ).moreCode(
      """<?php
        |namespace App;
        |use Lib\BaseClass;
        |class SubClass extends BaseClass {
        |  function bar() {
        |    parent::foo();
        |  }
        |}
        |""".stripMargin,
      fileName = "SubClass.php"
    )

    "resolve to the namespaced method of the parent class in the other file" in {
      val List(call) = cpg.call.codeExact("parent::foo()").l
      call.methodFullName shouldBe "Lib\\BaseClass.foo"
      call.staticReceiver shouldBe Some("Lib\\BaseClass")
      call.callee.fullName.l shouldBe List("Lib\\BaseClass.foo")
      call.callee.file.name.l shouldBe List("BaseClass.php")
    }
  }

  "static method calls that refer to parent in a namespace" should {
    val cpg = code("""<?php
        |namespace Lib;
        |class BaseClass {
        |  function foo() {}
        |}
        |class SubClass extends BaseClass {
        |  function bar() {
        |    parent::foo();
        |  }
        |}
        |""".stripMargin)

    "resolve to the namespaced parent class" in {
      val List(call) = cpg.call.codeExact("parent::foo()").l
      call.methodFullName shouldBe "Lib\\BaseClass.foo"
      call.staticReceiver shouldBe Some("Lib\\BaseClass")
    }
  }

  "calls to an unresolved parent method should use `$this` only when it is available" in {
    val cpg = code("""<?php
        |class SubClass extends ExternalBase {
        |  function instanceCaller() {
        |    parent::foo();
        |  }
        |  static function staticCaller() {
        |    parent::foo();
        |  }
        |}
        |""".stripMargin)

    cpg.method.nameExact("instanceCaller").call.codeExact("parent::foo()").argument(0).code.l shouldBe List("$this")
    val List(call) = cpg.method.nameExact("staticCaller").call.codeExact("parent::foo()").l
    call.receiver.l shouldBe Nil
    call.argumentOption(0) shouldBe None
  }

  "method calls with simple names should be correct" in {
    val cpg = code("""<?php
        |$f->foo($x);
        |""".stripMargin)

    inside(cpg.call.nameExact("foo").l) { case List(fooCall) =>
      fooCall.name shouldBe "foo"
      fooCall.methodFullName shouldBe """<unresolvedNamespace>.foo"""
      fooCall.dispatchType shouldBe DispatchTypes.DYNAMIC_DISPATCH
      fooCall.lineNumber shouldBe Some(2)
      fooCall.code shouldBe "$f->foo($x)"

      inside(fooCall.argument.l) { case List(fRecv: Identifier, xArg: Identifier) =>
        fRecv.name shouldBe "f"
        fRecv.code shouldBe "$f"
        fRecv.lineNumber shouldBe Some(2)

        xArg.name shouldBe "x"
        xArg.code shouldBe "$x"
      }
    }
  }

  "method calls with complex names should be correct" in {
    val cpg = code("""<?php
        |$$f->{$foo}($x);
        |""".stripMargin)

    inside(cpg.call.filter(_.name != Operators.fieldAccess).l) { case List(fooCall) =>
      fooCall.name shouldBe "$foo"
      fooCall.methodFullName shouldBe """<unresolvedNamespace>.$foo"""
      fooCall.dispatchType shouldBe DispatchTypes.DYNAMIC_DISPATCH
      fooCall.lineNumber shouldBe Some(2)
      fooCall.code shouldBe "$$f->$foo($x)"

      inside(fooCall.argument.l) { case List(fRecv: Identifier, xArg: Identifier) =>
        fRecv.name shouldBe "f"
        fRecv.code shouldBe "$$f"
        fRecv.lineNumber shouldBe Some(2)

        xArg.name shouldBe "x"
        xArg.code shouldBe "$x"
      }
    }
  }

  "the code field of Call with array unpack should be correct" in {
    val cpg = code("""
        |<?php
        |function test(...$param) { echo $param; }
        |$args = [1, 2, 3];
        |test(...$args);
        |""".stripMargin)
    val call = cpg.call("test").head
    call.code shouldBe "test(...$args)"
  }

  "static call in a static function to a static function" in {
    val cpg = code("""<?php
        |class Foo {
        |  static function foo() {
        |    self::bar();
        |
        |    new class(10) {
        |       function foz() {
        |         self::boz();
        |       }
        |
        |       static function boz() {}
        |    }
        |  }
        |
        |  private static function bar() {}
        |}
        |
        |Foo::bar();
        |""".stripMargin)

    cpg.method.name("foo").call.name("bar").methodFullName.l shouldBe List(s"Foo.bar")
    cpg.method.name("foz").call.name("boz").methodFullName.l shouldBe List(s"Foo.foo.anon-class-0.boz")
  }

  "a static call in a namespace should have a full name including the namespace path" in {
    val cpg = code("""<?php
        |
        |namespace Foo\Bar {
        |
        | function baz() {}
        |
        | baz()
        |
        |}
        |
        |>
        |""".stripMargin)

    cpg.call.nameExact("baz").methodFullName.l shouldBe List(s"Foo\\Bar\\baz")
  }

  "static call in a dynamic function" in {
    val cpg = code("""<?php
         |class Foo {
         |  function foo() {
         |    self::bar();
         |
         |    new class(10) {
         |       function foz() {
         |         self::boz();
         |       }
         |
         |       static function boz() {}
         |    }
         |  }
         |
         |  private static function bar() {}
         |}
         |""".stripMargin)
    cpg.method.name("foz").call.name("boz").methodFullName.l shouldBe List(s"Foo.foo.anon-class-0.boz")
    cpg.method.nameExact("foz").call.nameExact("boz").receiver.l shouldBe Nil
  }

  "a chained call from an external namespace should have normalized '.' method delimiters" in {
    val cpg = code("""
        |<?php
        |use Foo\Bar\Http;
        |
        |Http::retry(3)->timeout(10);
        |""".stripMargin)

    cpg.call("retry").methodFullName.head shouldBe "Foo\\Bar\\Http.retry"
    cpg.call("timeout").methodFullName.head shouldBe s"${Defines.UnresolvedNamespace}.timeout"
  }

  "chained calls should alias calls in receivers and bases" in {
    val cpg = code("""
        |<?php
        |function test($obj) {
        | return $obj->foo()->bar();
        |}
        |""".stripMargin)

    // These calls should only happen once, as per the code
    cpg.call("foo").size shouldBe 1
    cpg.call("bar").size shouldBe 1

    val foo = cpg.call("foo").head
    foo.code shouldBe "$obj->foo()"
    inside(cpg.call("foo").astChildren.l) { case (fa: Identifier) :: Nil =>
      fa.name shouldBe "obj"
      fa.code shouldBe "$obj"
    }

    val bar = cpg.call("bar").head
    bar.code shouldBe "$obj->foo()->bar()"
    inside(cpg.call("bar").astChildren.l) { case (fa: Call) :: Nil =>
      fa.name shouldBe "foo"
      fa.code shouldBe "$obj->foo()"
    }
  }

  "a call from a function from an external namespace should be static and have a fully qualified name" in {
    val cpg = code("""
        |<?php
        |use function Foo\Bar\baz;
        |
        |baz();
        |""".stripMargin)

    val baz = cpg.call("baz").head
    baz.name shouldBe "baz"
    baz.methodFullName shouldBe "Foo\\Bar\\baz"
    baz.dispatchType shouldBe DispatchTypes.STATIC_DISPATCH
  }

  "calls from an external (lowercased) type" should {
    val cpg = code("""
        |<?php
        |use Foo\Bar\baz;
        |
        |baz::test1();
        |(new baz)->test2();
        |""".stripMargin)

    "be fully qualified in the case of static calls" in {
      val test1 = cpg.call("test1").head
      test1.name shouldBe "test1"
      test1.methodFullName shouldBe "Foo\\Bar\\baz.test1"
      test1.dispatchType shouldBe DispatchTypes.STATIC_DISPATCH
      test1.staticReceiver shouldBe Some("Foo\\Bar\\baz")
    }

    "be unknown in the case of dynamic calls" in {
      val test2 = cpg.call("test2").head
      test2.name shouldBe "test2"
      test2.methodFullName shouldBe s"${Defines.UnresolvedNamespace}.test2"
      test2.dispatchType shouldBe DispatchTypes.DYNAMIC_DISPATCH
      test2.staticReceiver shouldBe None
    }
  }

  "a chained call with a lambda argument should generate precisely one lambda reference" in {
    val cpg = code("""
        |<?php
        |class Foo {
        | public function bar() {
        |        $batches = 0;
        |        BatchBuilder::factory()
        |            ->transferWith(function () use (&$batches) {
        |                $batches++;
        |            })
        |            ->build();
        |   }
        |}
        |""".stripMargin)

    cpg.expression.whereNot(_.astParent).size shouldBe 0
    cpg.call.argument.isMethodRef.size shouldBe 1
    val lambdaRef = cpg.call.argument.isMethodRef.head
    lambdaRef.methodFullName shouldBe "Foo.bar.<lambda>0"
  }

  "a call with a named argument should set the argumentName on that argument" in {
    val cpg = code("""<?php
        |foo(bar: $x);
        |""".stripMargin)
    val call = cpg.call.nameExact("foo").loneElement
    call.code shouldBe "foo(bar: $x)"
    inside(call.argument.l) { case List(xArg: Identifier) =>
      xArg.name shouldBe "x"
      xArg.code shouldBe "$x"
      xArg.argumentName shouldBe Some("bar")
    }
  }

  "a call with positional and named arguments should only set argumentName on named ones" in {
    val cpg = code("""<?php
        |foo($a, nameA: $b, nameB: $c);
        |""".stripMargin)
    val call = cpg.call.nameExact("foo").loneElement
    call.code shouldBe "foo($a, nameA: $b, nameB: $c)"
    inside(call.argument.l) { case List(aArg: Identifier, bArg: Identifier, cArg: Identifier) =>
      aArg.name shouldBe "a"
      aArg.code shouldBe "$a"
      aArg.argumentName shouldBe None

      bArg.name shouldBe "b"
      bArg.code shouldBe "$b"
      bArg.argumentName shouldBe Some("nameA")

      cArg.name shouldBe "c"
      cArg.code shouldBe "$c"
      cArg.argumentName shouldBe Some("nameB")
    }
  }

  "a call to a constructor should be static and have a correctly inferred method full name" in {
    val cpg = code("""
        |<?php
        |use NNN\Foo;
        |
        |$foo = new NNN\Foo();
        |""".stripMargin)

    val construct = cpg.call.nameExact(Domain.ConstructorMethodName).head

    construct.methodFullName shouldBe s"NNN\\Foo.${Domain.ConstructorMethodName}"
    construct.code shouldBe s"new NNN\\Foo()"
    construct.dispatchType shouldBe DispatchTypes.STATIC_DISPATCH
    construct.typeFullName shouldBe Defines.Any
    construct.dynamicTypeHintFullName shouldBe Seq.empty
  }

  "calls on callable arrays" should {
    val cpg = code("""<?php
        |class Foo {
        |  function __construct($b) {}
        |  function baz() {}
        |}
        |$b = $_GET["p1"];
        |array(new Foo($b), "baz")();
        |[$obj, 'myMethod']();
        |""".stripMargin)

    "be represented as __invoke calls on the callee expression" in {
      inside(cpg.call.nameExact(NameConstants.Invoke).l) { case List(longForm, shortForm) =>
        longForm.code shouldBe """array(new Foo($b), "baz")()"""
        longForm.methodFullName shouldBe s"${Defines.UnresolvedNamespace}.${NameConstants.Invoke}"
        longForm.dispatchType shouldBe DispatchTypes.DYNAMIC_DISPATCH
        longForm.receiver.isEmpty shouldBe false

        shortForm.code shouldBe "[$obj, 'myMethod']()"
        shortForm.methodFullName shouldBe s"${Defines.UnresolvedNamespace}.${NameConstants.Invoke}"
        shortForm.dispatchType shouldBe DispatchTypes.DYNAMIC_DISPATCH
        shortForm.receiver.isEmpty shouldBe false
      }
    }

    "keep the callee expression in the AST" in {
      // `new Foo($b)` inside the callable array must not be dropped from the graph
      val construct = cpg.call.nameExact(Domain.ConstructorMethodName).head
      construct.code shouldBe "new Foo($b)"
    }
  }

  "static calls with expression targets" should {
    val cpg = code("""<?php
        |class Bar {
        |  static function go($client, $method, $url, $options) {
        |    self::$client::$method($url, $options);
        |  }
        |}
        |""".stripMargin)

    "retain the callee expression and arguments" in {
      inside(cpg.call.nameExact("$method").l) { case List(staticCall) =>
        staticCall.code shouldBe "self::$client::$method($url, $options)"
        staticCall.dispatchType shouldBe DispatchTypes.STATIC_DISPATCH

        inside(staticCall.argument.l) { case List(base: Call, urlArg: Identifier, optionsArg: Identifier) =>
          base.code shouldBe "self::$client"
          base.argumentIndex shouldBe 0
          urlArg.name shouldBe "url"
          urlArg.argumentIndex shouldBe 1
          optionsArg.name shouldBe "options"
          optionsArg.argumentIndex shouldBe 2
        }
      }
    }
  }
}
