package io.joern.rubysrc2cpg.querying

import io.joern.rubysrc2cpg.passes.Defines
import io.joern.rubysrc2cpg.passes.Defines.RubyOperators
import io.joern.rubysrc2cpg.testfixtures.RubyCode2CpgFixture
import io.shiftleft.codepropertygraph.generated.{ModifierTypes, NodeTypes, Operators}
import io.shiftleft.codepropertygraph.generated.nodes.{Call, Literal}
import io.shiftleft.semanticcpg.language.*

class AccessModifierTests extends RubyCode2CpgFixture {

  "methods defined on the <main> level are private" in {
    val cpg = code("""
        |def foo
        |end
        |""".stripMargin)

    cpg.method("foo").head.isPrivate.size shouldBe 1
  }

  "a method should be public by default, with the `initialize` default constructor private" in {
    val cpg = code("""
        |class Foo
        | def bar
        | end
        |end
        |""".stripMargin)

    cpg.method("bar").head.isPublic.size shouldBe 1
    cpg.method(Defines.Initialize).head.isPrivate.size shouldBe 1
    cpg.method(Defines.TypeDeclBody).head.isPrivate.size shouldBe 1
  }

  "an access modifier should affect the visibility of subsequent method definitions" in {
    val cpg = code("""
        |class Foo
        | def bar
        | end
        |
        | private
        |
        | def baz
        | end
        |
        | def faz
        | end
        |
        |end
        |
        |class Baz
        | def test1
        | end
        |
        | protected
        |
        | def test2
        | end
        |end
        |""".stripMargin)

    cpg.method("bar").head.isPublic.size shouldBe 1

    cpg.method("baz").head.isPrivate.size shouldBe 1
    cpg.method("faz").head.isPrivate.size shouldBe 1

    cpg.method("test1").head.isPublic.size shouldBe 1
    cpg.method("test2").head.isProtected.size shouldBe 1
  }

  "nested types should 'remember' their access modifier mode according to scope" in {
    val cpg = code("""
        |class Foo
        | private
        |
        | class Bar
        |
        |   public
        |   def baz
        |   end
        |
        | end
        |
        | def test
        | end
        |end
        |""".stripMargin)

    cpg.method("baz").isPublic.size shouldBe 1
    cpg.method("test").isPrivate.size shouldBe 1
  }

  "an identifier sharing the same name as an access modifier in an unambiguous spot should not be confused" in {
    val cpg = code("""
        |  def message_params
        |    {
        |      private: @private
        |    }
        |  end
        |""".stripMargin)

    val privateKey  = cpg.literal(":private").head
    val indexAccess = privateKey.astParent.asInstanceOf[Call]
    indexAccess.name shouldBe Operators.indexAccess
    indexAccess.methodFullName shouldBe Operators.indexAccess
    indexAccess.code shouldBe "<tmp-0>[:private]"
  }

  "a bare access modifier at type level should create an operator call" in {
    val cpg = code("""
        |class Foo
        | private
        |
        | def bar
        | end
        |end
        |""".stripMargin)

    inside(cpg.call.nameExact(RubyOperators.privateModifier).l) { case modifierCall :: Nil =>
      modifierCall.methodFullName shouldBe RubyOperators.privateModifier
      modifierCall.code shouldBe "private"
    }

    cpg.method("bar").head.isPrivate.size shouldBe 1
  }

  "a bare access modifier at type level and on the same line as a method decl should create an operator call" in {
    val cpg = code("""
        |class Foo
        | private; def bar
        | end
        |end
        |""".stripMargin)

    inside(cpg.call.nameExact(RubyOperators.privateModifier).l) { case modifierCall :: Nil =>
      modifierCall.methodFullName shouldBe RubyOperators.privateModifier
      modifierCall.code shouldBe "private"
    }

    cpg.method("bar").head.isPrivate.size shouldBe 1
  }

  "protected modifier should create its own distinct operator call" ignore {
    val cpg = code("""
        |class Foo
        | protected
        |
        | def bar
        | end
        |end
        |""".stripMargin)

    inside(cpg.call.nameExact(RubyOperators.protectedModifier).l) { case modifierCall :: Nil =>
      modifierCall.methodFullName shouldBe RubyOperators.protectedModifier
      modifierCall.code shouldBe "protected"
    }

    cpg.method("bar").head.isProtected.size shouldBe 1
  }

  "private_class_method with a method declaration should create an operator call" in {
    val cpg = code("""
        |class Foo
        | private_class_method def self.bar(x)
        |   x
        | end
        |end
        |""".stripMargin)

    inside(cpg.call.nameExact(RubyOperators.privateClassMethod).l) { case modifierCall :: Nil =>
      modifierCall.methodFullName shouldBe RubyOperators.privateClassMethod
      modifierCall.argument.size shouldBe 1

      inside(modifierCall.argument.l) { case (sym: Literal) :: Nil =>
        sym.code shouldBe ":bar"
      }
    }
  }

  "public with a symbol argument should create an operator call with the symbol as argument" in {
    val cpg = code("""
        |class Foo
        |  def bar
        |  end
        |
        |  public :bar
        |end
        |""".stripMargin)

    inside(cpg.call.nameExact(RubyOperators.publicModifier).l) { case modifierCall :: Nil =>
      modifierCall.methodFullName shouldBe RubyOperators.publicModifier
      modifierCall.code shouldBe "public :bar"

      inside(modifierCall.argument.l) { case (sym: Literal) :: Nil =>
        sym.code shouldBe ":bar"
      }
    }

    cpg.method("bar").head.isPublic.size shouldBe 1
  }

  "private with a symbol argument should create an operator call with the symbol as argument" in {
    val cpg = code("""
        |class Foo
        |  def bar
        |  end
        |
        |  private :bar
        |end
        |""".stripMargin)

    inside(cpg.call.nameExact(RubyOperators.privateModifier).l) { case modifierCall :: Nil =>
      modifierCall.methodFullName shouldBe RubyOperators.privateModifier
      modifierCall.code shouldBe "private :bar"

      inside(modifierCall.argument.l) { case (sym: Literal) :: Nil =>
        sym.code shouldBe ":bar"
      }
    }
  }

  "protected with a symbol argument should create an operator call with the symbol as argument" in {
    val cpg = code("""
        |class Foo
        |  def bar
        |  end
        |
        |  protected :bar
        |end
        |""".stripMargin)

    inside(cpg.call.nameExact(RubyOperators.protectedModifier).l) { case modifierCall :: Nil =>
      modifierCall.methodFullName shouldBe RubyOperators.protectedModifier
      modifierCall.code shouldBe "protected :bar"

      inside(modifierCall.argument.l) { case (sym: Literal) :: Nil =>
        sym.code shouldBe ":bar"
      }
    }
  }

  "private_class_method with a symbol argument should create an operator call" in {
    val cpg = code("""
        |class Foo
        |  def self.bar
        |  end
        |
        |  private_class_method :bar
        |end
        |""".stripMargin)

    inside(cpg.call.nameExact(RubyOperators.privateClassMethod).l) { case modifierCall :: Nil =>
      modifierCall.methodFullName shouldBe RubyOperators.privateClassMethod
      modifierCall.code shouldBe "private_class_method :bar"

      inside(modifierCall.argument.l) { case (sym: Literal) :: Nil =>
        sym.code shouldBe ":bar"
      }
    }
  }

  "public_class_method with a symbol argument should create an operator call" in {
    val cpg = code("""
        |class Foo
        |  private_class_method def self.bar
        |  end
        |
        |  public_class_method :bar
        |end
        |""".stripMargin)

    inside(cpg.call.nameExact(RubyOperators.publicClassMethod).l) { case modifierCall :: Nil =>
      modifierCall.methodFullName shouldBe RubyOperators.publicClassMethod
      modifierCall.code shouldBe "public_class_method :bar"

      inside(modifierCall.argument.l) { case (sym: Literal) :: Nil =>
        sym.code shouldBe ":bar"
      }
    }
  }

  "private with multiple symbol arguments should pass all arguments to the operator call" in {
    val cpg = code("""
        |class Foo
        |  def bar; end
        |  def baz; end
        |  private :bar, :baz
        |end
        |""".stripMargin)

    inside(cpg.call.nameExact(RubyOperators.privateModifier).l) { case modifierCall :: Nil =>
      modifierCall.code shouldBe "private :bar, :baz"

      inside(modifierCall.argument.l) { case (sym1: Literal) :: (sym2: Literal) :: Nil =>
        sym1.code shouldBe ":bar"
        sym2.code shouldBe ":baz"
      }
    }
  }

  "private def bar should create an operator call with the method definition as argument" in {
    val cpg = code("""
        |class Foo
        |  private def bar
        |  end
        |end
        |""".stripMargin)

    inside(cpg.call.nameExact(RubyOperators.privateModifier).l) { case modifierCall :: Nil =>
      modifierCall.methodFullName shouldBe RubyOperators.privateModifier
      modifierCall.argument.size shouldBe 1
    }

    cpg.method("bar").head.isPrivate.size shouldBe 1
  }

  "private inside a method body should create an operator call without changing scope state" in {
    val cpg = code("""
        |class Foo
        |  def foo
        |    private
        |  end
        |end
        |""".stripMargin)

    cpg.method("foo").head.isPublic.size shouldBe 1

    inside(cpg.method("foo").body.ast.isCall.nameExact(RubyOperators.privateModifier).l) { case modifierCall :: Nil =>
      modifierCall.name shouldBe RubyOperators.privateModifier
    }
  }

  "targeted private :bar" should {
    val cpg = code("""
        |class Foo
        |  def bar; end
        |  private :bar
        |  def baz; end
        |end
        |""".stripMargin)

    "correctly represent the operator call" in {
      inside(cpg.call.nameExact(RubyOperators.privateModifier).l) { case modifierCall :: Nil =>
        modifierCall.code shouldBe "private :bar"

        inside(modifierCall.argument.l) { case (sym: Literal) :: Nil =>
          sym.code shouldBe ":bar"
        }
      }
    }

    "make bar private" in {
      cpg.method("bar").head.isPrivate.size shouldBe 1
    }

    "not change default visibility for subsequent methods" in {
      cpg.method("baz").head.isPublic.size shouldBe 1
    }
  }

  "retroactive protected :bar" should {
    val cpg = code("""
        |class Foo
        |  def bar; end
        |  protected :bar
        |end
        |""".stripMargin)

    "correctly represent the operator call" in {
      inside(cpg.call.nameExact(RubyOperators.protectedModifier).l) { case modifierCall :: Nil =>
        modifierCall.code shouldBe "protected :bar"

        inside(modifierCall.argument.l) { case (sym: Literal) :: Nil =>
          sym.code shouldBe ":bar"
        }
      }
    }

    "make bar protected" in {
      cpg.method("bar").head.isProtected.size shouldBe 1
    }
  }

  "private_class_method :bar" should {
    val cpg = code("""
        |class Foo
        |  def self.bar; end
        |  private_class_method :bar
        |end
        |""".stripMargin)

    "correctly represent the operator call" in {
      inside(cpg.call.nameExact(RubyOperators.privateClassMethod).l) { case modifierCall :: Nil =>
        modifierCall.code shouldBe "private_class_method :bar"

        inside(modifierCall.argument.l) { case (sym: Literal) :: Nil =>
          sym.code shouldBe ":bar"
        }
      }
    }

    "make singleton method bar private" in {
      cpg.method("bar").head.isPrivate.size shouldBe 1
    }
  }

  "public_class_method :bar after private_class_method" should {
    val cpg = code("""
        |class Foo
        |  private_class_method def self.bar; end
        |  public_class_method :bar
        |end
        |""".stripMargin)

    "correctly represent the operator call" in {
      inside(cpg.call.nameExact(RubyOperators.publicClassMethod).l) { case modifierCall :: Nil =>
        modifierCall.code shouldBe "public_class_method :bar"

        inside(modifierCall.argument.l) { case (sym: Literal) :: Nil =>
          sym.code shouldBe ":bar"
        }
      }
    }

    "restore singleton method to public" in {
      cpg.method("bar").head.isPublic.size shouldBe 1
    }
  }

  "private with multiple symbol arguments" should {
    val cpg = code("""
        |class Foo
        |  def bar; end
        |  def baz; end
        |  private :bar, :baz
        |end
        |""".stripMargin)

    "correctly represent the operator call" in {
      inside(cpg.call.nameExact(RubyOperators.privateModifier).l) { case modifierCall :: Nil =>
        modifierCall.code shouldBe "private :bar, :baz"

        inside(modifierCall.argument.l) { case (sym1: Literal) :: (sym2: Literal) :: Nil =>
          sym1.code shouldBe ":bar"
          sym2.code shouldBe ":baz"
        }
      }
    }

    "make both methods private" in {
      cpg.method("bar").head.isPrivate.size shouldBe 1
      cpg.method("baz").head.isPrivate.size shouldBe 1
    }
  }

  "private_class_method with multiple symbol arguments" should {
    val cpg = code("""
        |class Foo
        |  def self.bar; end
        |  def self.baz; end
        |  private_class_method :bar, :baz
        |end
        |""".stripMargin)

    "correctly represent the operator call" in {
      inside(cpg.call.nameExact(RubyOperators.privateClassMethod).l) { case modifierCall :: Nil =>
        modifierCall.code shouldBe "private_class_method :bar, :baz"

        inside(modifierCall.argument.l) { case (sym1: Literal) :: (sym2: Literal) :: Nil =>
          sym1.code shouldBe ":bar"
          sym2.code shouldBe ":baz"
        }
      }
    }

    "make both singleton methods private" in {
      cpg.method("bar").head.isPrivate.size shouldBe 1
      cpg.method("baz").head.isPrivate.size shouldBe 1
    }
  }

  "private_class_method with an array literal" should {
    val cpg = code("""
        |class Foo
        |  def self.bar; end
        |  def self.baz; end
        |  private_class_method %i[
        |    bar
        |    baz
        |  ]
        |end
        |""".stripMargin)

    "correctly represent the access modifier call" in {
      inside(cpg.call.nameExact(RubyOperators.privateClassMethod).l) { case modifierCall :: Nil =>
        modifierCall.methodFullName shouldBe RubyOperators.privateClassMethod
      }
    }

    "make both singleton methods private" in {
      cpg.method("bar").head.isPrivate.size shouldBe 1
      cpg.method("baz").head.isPrivate.size shouldBe 1
    }

    "not produce orphaned tmp identifiers" in {
      cpg.identifier.nameExact("<tmp-0>").method.size should not be 0
    }
  }

  "visibility can be re-opened: private then public" in {
    val cpg = code("""
        |class Foo
        |  private
        |  def bar; end
        |  public
        |  def baz; end
        |end
        |""".stripMargin)

    cpg.method("bar").head.isPrivate.size shouldBe 1
    cpg.method("baz").head.isPublic.size shouldBe 1
  }

  "access modifier operator calls" should {
    val cpg = code("""
        |class Foo
        |  def bar; end
        |  private :bar
        |  private_class_method :bar
        |end
        |""".stripMargin)

    "be inside the <body> method, not direct TYPE_DECL children" in {
      val bodyMethod = cpg.typeDecl.name("Foo").method.nameExact(Defines.TypeDeclBody).head

      inside(bodyMethod.body.ast.isCall.nameExact(RubyOperators.privateModifier).l) { case modifierCall :: Nil =>
        modifierCall.code shouldBe "private :bar"
      }

      inside(bodyMethod.body.ast.isCall.nameExact(RubyOperators.privateClassMethod).l) { case modifierCall :: Nil =>
        modifierCall.code shouldBe "private_class_method :bar"
      }
    }
  }

  "inline method definitions passed to access modifiers should lower their bodies" in {
    val cpg = code("""
        |class Foo
        |  private def private_method(value)
        |    puts(value)
        |  end
        |
        |  protected def protected_method(value)
        |    puts(value)
        |  end
        |
        |  public def public_method(value)
        |    puts(value)
        |  end
        |end
        |""".stripMargin)

    cpg.method("private_method").head.isPrivate.size shouldBe 1
    cpg.method("protected_method").head.isProtected.size shouldBe 1
    cpg.method("public_method").head.isPublic.size shouldBe 1
    cpg.method("private_method").body.ast.isCall.name("puts").size shouldBe 1
    cpg.method("protected_method").body.ast.isCall.name("puts").size shouldBe 1
    cpg.method("public_method").body.ast.isCall.name("puts").size shouldBe 1
  }

  "an inline method definition passed to private_class_method should lower its body" in {
    val cpg = code("""
        |class Foo
        |  private_class_method def self.class_method(value)
        |    puts(value)
        |  end
        |end
        |""".stripMargin)

    val method = cpg.method("class_method").head
    method.isPrivate.size shouldBe 1
    method.astParentType shouldBe NodeTypes.TYPE_DECL
    method.astParentFullName shouldBe s"Test0.rb:${Defines.Main}.Foo"
    method.body.ast.isCall.name("puts").size shouldBe 1

    val member = cpg.member("class_method").head
    member.astParentType shouldBe NodeTypes.TYPE_DECL
    member.astParentFullName shouldBe s"Test0.rb:${Defines.Main}.Foo<class>"
  }

  "an inline method definition passed to module_function should lower its body" in {
    val cpg = code("""
        |module Foo
        |  module_function def module_method(value)
        |    puts(value)
        |  end
        |end
        |""".stripMargin)

    cpg.method("module_method").body.ast.isCall.name("puts").size shouldBe 1
    cpg.call.nameExact("module_function").head.argument.isLiteral.codeExact(":module_method").size shouldBe 1
  }

  "an inline method definition assigned in expression position should lower its body" in {
    val cpg = code("""
        |class Foo
        |  def test
        |    x = private def foo(value)
        |      puts(value)
        |    end
        |  end
        |end
        |""".stripMargin)

    cpg.method("foo").body.ast.isCall.name("puts").size shouldBe 1
    cpg.call.nameExact(RubyOperators.privateModifier).argument.isLiteral.codeExact(":foo").size shouldBe 1
  }

  "an inline method definition at program scope should lower its body and method ref" in {
    val cpg = code("""
        |private def foo(value)
        |  puts(value)
        |end
        |""".stripMargin)

    cpg.method("foo").body.ast.isCall.name("puts").size shouldBe 1
    cpg.call.nameExact(RubyOperators.privateModifier).argument.isLiteral.codeExact(":foo").size shouldBe 1
    cpg.methodRef.methodFullName(s"Test0.rb:${Defines.Main}.foo").codeExact("def foo (...)").size shouldBe 1
  }

  "an inline singleton method definition on an object should lower its body" in {
    val cpg = code("""
        |class Foo
        |  obj = Object.new
        |  private def (obj).foo(value)
        |    puts(value)
        |  end
        |end
        |""".stripMargin)

    val foo = cpg.method("foo").head
    foo.isPrivate.size shouldBe 1
    foo.body.ast.isCall.name("puts").size shouldBe 1
    cpg.methodRef.methodFullName(foo.fullName).size shouldBe 0
    cpg.typeRef.typeFullName(foo.fullName).size shouldBe 0
  }

  "private_class_method on a singleton method should not affect an instance method with the same name" in {
    val cpg = code("""
        |class Foo
        |  private_class_method def self.foo
        |  end
        |
        |  def foo
        |  end
        |end
        |""".stripMargin)

    val foos         = cpg.method.nameExact("foo").l
    val singletonFoo = foos.filter(_.modifier.modifierType.l.contains(ModifierTypes.STATIC)).head
    val instanceFoo  = foos.filterNot(_.modifier.modifierType.l.contains(ModifierTypes.STATIC)).head

    singletonFoo.isPrivate.size shouldBe 1
    instanceFoo.isPublic.size shouldBe 1
  }

  "singleton methods should have the same AST parent with and without a modifier" in {
    val classCpg = code("""
        |class Foo
        |  def self.plain_foo
        |  end
        |
        |  private_class_method def self.modified_foo
        |  end
        |end
        |""".stripMargin)

    val plainClassFoo    = classCpg.method("plain_foo").head
    val modifiedClassFoo = classCpg.method("modified_foo").head
    modifiedClassFoo.astParentType shouldBe plainClassFoo.astParentType
    modifiedClassFoo.astParentFullName shouldBe plainClassFoo.astParentFullName
    plainClassFoo.astParentType shouldBe NodeTypes.TYPE_DECL
    plainClassFoo.astParentFullName shouldBe s"Test0.rb:${Defines.Main}.Foo"

    val programCpg = code("""
        |def self.plain_foo
        |end
        |
        |private_class_method def self.modified_foo
        |end
        |""".stripMargin)

    val plainProgramFoo    = programCpg.method("plain_foo").head
    val modifiedProgramFoo = programCpg.method("modified_foo").head
    modifiedProgramFoo.astParentType shouldBe plainProgramFoo.astParentType
    modifiedProgramFoo.astParentFullName shouldBe plainProgramFoo.astParentFullName
    plainProgramFoo.astParentType shouldBe NodeTypes.METHOD
    plainProgramFoo.astParentFullName shouldBe s"Test0.rb:${Defines.Main}"

    val nestedCpg = code("""
        |class Foo
        |  def meth
        |    def self.plain_foo
        |    end
        |
        |    private_class_method def self.modified_foo
        |    end
        |  end
        |end
        |""".stripMargin)

    val plainNestedFoo    = nestedCpg.method("plain_foo").head
    val modifiedNestedFoo = nestedCpg.method("modified_foo").head
    modifiedNestedFoo.astParentType shouldBe plainNestedFoo.astParentType
    modifiedNestedFoo.astParentFullName shouldBe plainNestedFoo.astParentFullName
    plainNestedFoo.astParentType shouldBe NodeTypes.METHOD
    plainNestedFoo.astParentFullName shouldBe s"Test0.rb:${Defines.Main}.Foo.meth"
  }

}
