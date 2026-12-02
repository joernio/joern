package io.joern.c2cpg.passes.ast

import io.joern.c2cpg.parser.FileDefaults
import io.joern.c2cpg.testfixtures.C2CpgSuite
import io.shiftleft.codepropertygraph.generated.Cpg
import io.shiftleft.codepropertygraph.generated.DispatchTypes
import io.shiftleft.semanticcpg.language.*

class VirtualDispatchTests extends C2CpgSuite(FileDefaults.CppExt) {

  implicit val resolver: NoResolve.type = NoResolve

  "A member function of a class that also has non-virtual members" should {
    val cpg = code("""
        |struct Base {
        |  virtual void keywordKept();
        |  virtual void overrideOnly();
        |  virtual void finalOnly();
        |  virtual void noSpecifier();
        |  virtual void hidden(int);
        |  void notVirtual();
        |};
        |struct Mid : Base {
        |  virtual void keywordKept();
        |  void overrideOnly() override;
        |  void finalOnly() final;
        |  void noSpecifier();
        |  void hidden(double);
        |  void notVirtual();
        |};
        |void Base::keywordKept() {}
        |void Base::overrideOnly() {}
        |void Base::finalOnly() {}
        |void Base::noSpecifier() {}
        |void Base::hidden(int) {}
        |void Base::notVirtual() {}
        |void Mid::keywordKept() {}
        |void Mid::overrideOnly() {}
        |void Mid::finalOnly() {}
        |void Mid::noSpecifier() {}
        |void Mid::hidden(double) {}
        |void Mid::notVirtual() {}
        |void callSites(Base* b, Mid* m) {
        |  b->keywordKept();
        |  m->keywordKept();
        |  m->overrideOnly();
        |  m->finalOnly();
        |  m->noSpecifier();
        |  m->hidden(1.0);
        |  m->notVirtual();
        |}
        |""".stripMargin)

    "dispatch dynamically when the keyword is spelled" in {
      inside(cpg.call.codeExact("m->keywordKept()").l) { case List(call) =>
        call.methodFullName shouldBe "Mid.keywordKept:void()"
        call.dispatchType shouldBe DispatchTypes.DYNAMIC_DISPATCH
        call.receiver.code.l shouldBe List("m")
      }
    }

    "dispatch dynamically for an override without the keyword" in {
      inside(cpg.call.codeExact("m->overrideOnly()").l) { case List(call) =>
        call.methodFullName shouldBe "Mid.overrideOnly:void()"
        call.dispatchType shouldBe DispatchTypes.DYNAMIC_DISPATCH
        call.receiver.code.l shouldBe List("m")
        call.callee.fullName.l shouldBe List("Mid.overrideOnly:void()")
      }
    }

    "dispatch dynamically for an override declared final" in {
      inside(cpg.call.codeExact("m->finalOnly()").l) { case List(call) =>
        call.methodFullName shouldBe "Mid.finalOnly:void()"
        call.dispatchType shouldBe DispatchTypes.DYNAMIC_DISPATCH
        call.receiver.code.l shouldBe List("m")
      }
    }

    "dispatch dynamically for an override with no specifier" in {
      inside(cpg.call.codeExact("m->noSpecifier()").l) { case List(call) =>
        call.methodFullName shouldBe "Mid.noSpecifier:void()"
        call.dispatchType shouldBe DispatchTypes.DYNAMIC_DISPATCH
        call.receiver.code.l shouldBe List("m")
      }
    }

    "dispatch dynamically through a base class pointer" in {
      inside(cpg.call.codeExact("b->keywordKept()").l) { case List(call) =>
        call.methodFullName shouldBe "Base.keywordKept:void()"
        call.dispatchType shouldBe DispatchTypes.DYNAMIC_DISPATCH
      }
    }

    "dispatch statically for a member that hides rather than overrides" in {
      inside(cpg.call.codeExact("m->hidden(1.0)").l) { case List(call) =>
        call.methodFullName shouldBe "Mid.hidden:void(double)"
        call.dispatchType shouldBe DispatchTypes.STATIC_DISPATCH
      }
    }

    "dispatch statically for a non-virtual member of the same class" in {
      inside(cpg.call.codeExact("m->notVirtual()").l) { case List(call) =>
        call.methodFullName shouldBe "Mid.notVirtual:void()"
        call.dispatchType shouldBe DispatchTypes.STATIC_DISPATCH
        call.callee.fullName.l shouldBe List("Mid.notVirtual:void()")
      }
    }
  }

  "An override two levels below the keyword" should {
    val cpg = code("""
        |struct Root {
        |  virtual void deep();
        |};
        |struct Middle : Root {
        |  void deep() override;
        |};
        |struct Leaf : Middle {
        |  void deep() override;
        |};
        |void Root::deep() {}
        |void Middle::deep() {}
        |void Leaf::deep() {}
        |void callSite(Leaf* l) { l->deep(); }
        |""".stripMargin)

    "dispatch dynamically" in {
      inside(cpg.call.codeExact("l->deep()").l) { case List(call) =>
        call.methodFullName shouldBe "Leaf.deep:void()"
        call.dispatchType shouldBe DispatchTypes.DYNAMIC_DISPATCH
      }
    }
  }

  "A virtual call operator" should {
    val cpg = code("""
        |struct Base {
        |  virtual int operator()(int);
        |};
        |struct Mid : Base {
        |  int operator()(int) override;
        |};
        |struct Plain {
        |  int operator()(int);
        |};
        |void callSites(Mid& mid, Plain& plain) {
        |  mid(1);
        |  plain(1);
        |}
        |""".stripMargin)

    "dispatch dynamically for an override without the keyword" in {
      inside(cpg.call.codeExact("mid(1)").l) { case List(call) =>
        call.methodFullName shouldBe "Mid.():int(int)"
        call.dispatchType shouldBe DispatchTypes.DYNAMIC_DISPATCH
      }
    }

    "dispatch statically when the call operator is not virtual" in {
      inside(cpg.call.codeExact("plain(1)").l) { case List(call) =>
        call.methodFullName shouldBe "Plain.():int(int)"
        call.dispatchType shouldBe DispatchTypes.STATIC_DISPATCH
      }
    }
  }

  "A pure virtual member function" should {
    val cpg = code("""
        |struct Abstract {
        |  virtual void withKeyword() = 0;
        |  virtual void reDeclared() = 0;
        |};
        |struct Impl : Abstract {
        |  void reDeclared() = 0;
        |};
        |void callSites(Abstract* a, Impl* i) {
        |  a->withKeyword();
        |  i->reDeclared();
        |}
        |""".stripMargin)

    "dispatch dynamically in both spellings" in {
      inside(cpg.call.codeExact("a->withKeyword()").l) { case List(call) =>
        call.methodFullName shouldBe "Abstract.withKeyword:void()"
        call.dispatchType shouldBe DispatchTypes.DYNAMIC_DISPATCH
      }
      inside(cpg.call.codeExact("i->reDeclared()").l) { case List(call) =>
        call.methodFullName shouldBe "Impl.reDeclared:void()"
        call.dispatchType shouldBe DispatchTypes.DYNAMIC_DISPATCH
      }
    }
  }

  "A member function of a class with no virtual members at all" should {
    val cpg = code("""
        |struct Plain {
        |  void ordinary();
        |};
        |struct Derived : Plain {
        |  void alsoOrdinary();
        |};
        |void callSites(Plain* p, Derived* d) {
        |  p->ordinary();
        |  d->alsoOrdinary();
        |}
        |""".stripMargin)

    "dispatch statically" in {
      inside(cpg.call.codeExact("p->ordinary()").l) { case List(call) =>
        call.methodFullName shouldBe "Plain.ordinary:void()"
        call.dispatchType shouldBe DispatchTypes.STATIC_DISPATCH
        call.receiver.l shouldBe empty
      }
      inside(cpg.call.codeExact("d->alsoOrdinary()").l) { case List(call) =>
        call.methodFullName shouldBe "Derived.alsoOrdinary:void()"
        call.dispatchType shouldBe DispatchTypes.STATIC_DISPATCH
      }
    }
  }

  "A virtual call through a class that inherits the method" should {
    def callees(cpg: Cpg, callCode: String): List[String] =
      cpg.call.codeExact(callCode).callee.fullName.l.sorted

    "reach the inherited method and its overrides in the receiver's subclasses, not in the base's other subclasses" in {
      val cpg = code("""
          |struct B { virtual void v(int); };
          |struct D : B {};
          |struct E : B { void v(int); };
          |struct F : D { void v(int); };
          |void use(D *pd) { pd->v(2); }
          |""".stripMargin)
      callees(cpg, "pd->v(2)") shouldBe List("B.v:void(int)", "F.v:void(int)")
    }

    "reach overrides at any depth and through each base, and stay with its own overrides where its class overrides" in {
      val cpg = code("""
          |struct B { virtual void v(int n) {} void s(int n) {} };
          |struct D : B {};
          |struct E : B { void v(int n) override {} };
          |struct F : D { void v(int n) override {} };
          |struct G : F { void v(int n) override {} };
          |struct Other { virtual void o() {} };
          |struct M : D, Other { void v(int n) override {} };
          |void viaD(D *pd) { pd->v(2); }
          |void viaF(F *pf) { pf->v(3); }
          |void viaB(B *pb) { pb->v(4); }
          |void viaStatic(D *pd) { pd->s(5); }
          |""".stripMargin)
      callees(cpg, "pd->v(2)") shouldBe List("B.v:void(int)", "F.v:void(int)", "G.v:void(int)", "M.v:void(int)")
      callees(cpg, "pf->v(3)") shouldBe List("F.v:void(int)", "G.v:void(int)")
      callees(cpg, "pb->v(4)") shouldBe
        List("B.v:void(int)", "E.v:void(int)", "F.v:void(int)", "G.v:void(int)", "M.v:void(int)")
      inside(cpg.call.codeExact("pd->s(5)").l) { case List(call) =>
        call.dispatchType shouldBe DispatchTypes.STATIC_DISPATCH
        call.callee.l should have size 1
      }
    }

    "reach the method of the nearest superclass that defines it, not the methods that one overrides" in {
      val cpg = code("""
          |struct B { virtual void v(int n) {} };
          |struct C : B { void v(int n) override {} };
          |struct D : C {};
          |struct E : D { void v(int n) override {} };
          |void viaD(D *pd) { pd->v(2); }
          |""".stripMargin)
      callees(cpg, "pd->v(2)") shouldBe List("C.v:void(int)", "E.v:void(int)")
    }

    "reach the base's method and the overrides where they are defined outside their classes" in {
      val cpg = code("""
          |struct B { virtual void v(int); };
          |struct D : B {};
          |struct E : B { void v(int) override; };
          |struct F : D { void v(int) override; };
          |void B::v(int) {}
          |void E::v(int) {}
          |void F::v(int) {}
          |void use(D *pd) { pd->v(2); }
          |""".stripMargin)
      callees(cpg, "pd->v(2)") shouldBe List("B.v:void(int)", "F.v:void(int)")
    }

    "reach the final overriders of a virtual base that several bases share" in {
      val cpg = code("""
          |struct B { virtual void v(int n) {} };
          |struct C1 : virtual B {};
          |struct C2 : virtual B { void v(int n) override {} };
          |struct D : C1, C2 {};
          |void viaC1(C1 *p) { p->v(1); }
          |void viaD(D *p) { p->v(2); }
          |void viaB(B *p) { p->v(3); }
          |""".stripMargin)
      callees(cpg, "p->v(1)") shouldBe List("B.v:void(int)", "C2.v:void(int)")
      callees(cpg, "p->v(2)") shouldBe List("C2.v:void(int)")
      callees(cpg, "p->v(3)") shouldBe List("B.v:void(int)", "C2.v:void(int)")
    }

    "reach the method and its overrides where the receiver's class defines it and has a virtual base" in {
      val cpg = code("""
          |struct B { virtual void v(int n) {} };
          |struct C1 : virtual B { void v(int n) override {} };
          |struct C2 : virtual B {};
          |struct D : C1, C2 { void v(int n) override {} };
          |void viaC1(C1 *p) { p->v(1); }
          |""".stripMargin)
      callees(cpg, "p->v(1)") shouldBe List("C1.v:void(int)", "D.v:void(int)")
    }

    "reach the overrides through each non-virtual base separately" in {
      val cpg = code("""
          |struct A { virtual void v(int n) {} };
          |struct B { virtual void v(int n) {} };
          |struct D : A, B { void v(int n) override {} };
          |void viaA(A *p) { p->v(1); }
          |void viaB(B *p) { p->v(2); }
          |""".stripMargin)
      callees(cpg, "p->v(1)") shouldBe List("A.v:void(int)", "D.v:void(int)")
      callees(cpg, "p->v(2)") shouldBe List("B.v:void(int)", "D.v:void(int)")
    }

    "keep the members of a nested class, defined outside it, apart from those of the enclosing class" in {
      val cpg = code("""
          |struct Outer {
          |  struct Inner { virtual void f(int); };
          |  virtual void f(int);
          |};
          |struct InnerD : Outer::Inner { void f(int) override; };
          |struct OuterD : Outer { void f(int) override; };
          |struct OuterE : OuterD {};
          |void Outer::Inner::f(int) {}
          |void Outer::f(int) {}
          |void InnerD::f(int) {}
          |void OuterD::f(int) {}
          |void viaInner(Outer::Inner *p) { p->f(1); }
          |void viaOuter(Outer *p) { p->f(2); }
          |void viaOuterE(OuterE *p) { p->f(3); }
          |""".stripMargin)
      callees(cpg, "p->f(1)") shouldBe List("InnerD.f:void(int)", "Outer.Inner.f:void(int)")
      callees(cpg, "p->f(2)") shouldBe List("Outer.f:void(int)", "OuterD.f:void(int)")
      callees(cpg, "p->f(3)") shouldBe List("OuterD.f:void(int)")
    }

    "find the members of a class template, defined outside it, and their overrides" in {
      val cpg = code("""
          |template <typename T> struct Box { virtual void take(int); };
          |template <typename T> void Box<T>::take(int) {}
          |template <typename T> struct Cell : Box<T> { void take(int) override; };
          |template <typename T> void Cell<T>::take(int) {}
          |struct IntBox : Box<int> { void take(int) override; };
          |void IntBox::take(int) {}
          |struct Sub : IntBox {};
          |void viaBox(Box<int> *b) { b->take(1); }
          |void viaSub(Sub *s) { s->take(2); }
          |""".stripMargin)
      callees(cpg, "b->take(1)") shouldBe List("Box.take:void(int)", "Cell.take:void(int)", "IntBox.take:void(int)")
      callees(cpg, "s->take(2)") shouldBe List("IntBox.take:void(int)")
    }
  }
}
