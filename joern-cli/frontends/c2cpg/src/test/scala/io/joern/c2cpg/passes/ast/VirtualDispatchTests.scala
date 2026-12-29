package io.joern.c2cpg.passes.ast

import flatgraph.DiffGraphApplier
import io.joern.c2cpg.parser.FileDefaults
import io.joern.c2cpg.testfixtures.C2CpgSuite
import io.joern.x2cpg.frontendspecific.c2cpg.CPostProcessing
import io.joern.x2cpg.frontendspecific.c2cpg.CppVirtualCallLinker
import io.joern.x2cpg.frontendspecific.c2cpg.Defines.{CalledDeclarationTag, OverriddenMethodTag}
import io.shiftleft.codepropertygraph.generated.Cpg
import io.shiftleft.codepropertygraph.generated.DispatchTypes
import io.shiftleft.codepropertygraph.generated.EdgeTypes
import io.shiftleft.codepropertygraph.generated.nodes.Call
import io.shiftleft.semanticcpg.Overlays
import io.shiftleft.semanticcpg.language.*

class VirtualDispatchTests extends C2CpgSuite(FileDefaults.CppExt, withPostProcessing = true) {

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

  "A virtual call through a class with a using-declaration" should {
    def callees(cpg: Cpg, callCode: String): List[String] =
      cpg.call.codeExact(callCode).callee.fullName.l.sorted

    "reach only the method the using-declaration names, of the two the class inherits" in {
      val cpg = code("""
          |struct A { virtual int f() { return 1; } };
          |struct B { virtual int f() { return 2; } };
          |struct D : A, B { using A::f; };
          |int call(D *p) { return p->f(); }
          |""".stripMargin)
      callees(cpg, "p->f()") shouldBe List("A.f:int()")
    }

    "reach that method's overrides in the class's subclasses" in {
      val cpg = code("""
          |struct A { virtual int f() { return 1; } };
          |struct B { virtual int f() { return 2; } };
          |struct D : A, B { using A::f; };
          |struct E : D { int f() override { return 3; } };
          |int call(D *p) { return p->f(); }
          |""".stripMargin)
      callees(cpg, "p->f()") shouldBe List("A.f:int()", "E.f:int()")
    }

    "reach the method and its overrides where the class has one base" in {
      val cpg = code("""
          |struct A { virtual int f() { return 1; } };
          |struct D : A { using A::f; };
          |struct E : D { int f() override { return 3; } };
          |int call(D *p) { return p->f(); }
          |""".stripMargin)
      callees(cpg, "p->f()") shouldBe List("A.f:int()", "E.f:int()")
    }

    "reach only the named method where a superclass holds the using-declaration" in {
      val cpg = code("""
          |struct A { virtual int f() { return 1; } };
          |struct B { virtual int f() { return 2; } };
          |struct M : A, B { using A::f; };
          |struct D : M {};
          |struct E : D { int f() override { return 3; } };
          |int viaM(M *p) { return p->f(); }
          |int viaD(D *q) { return q->f(); }
          |""".stripMargin)
      callees(cpg, "p->f()") shouldBe List("A.f:int()", "E.f:int()")
      callees(cpg, "q->f()") shouldBe List("A.f:int()", "E.f:int()")
    }

    "reach only the named method where the class also declares an overload" in {
      val cpg = code("""
          |struct A { virtual int f() { return 1; } };
          |struct B { virtual int f() { return 2; } };
          |struct D : A, B { using A::f; int f(int n) { return n; } };
          |int call(D *p) { return p->f() + p->f(4); }
          |""".stripMargin)
      callees(cpg, "p->f()") shouldBe List("A.f:int()")
      callees(cpg, "p->f(4)") shouldBe List("D.f:int(int)")
    }

    "reach the final overrider on the path to the named class" in {
      val cpg = code("""
          |struct A { virtual int f() { return 1; } };
          |struct B : A { int f() override { return 2; } };
          |struct D : B { using A::f; };
          |int call(D *p) { return p->f(); }
          |""".stripMargin)
      callees(cpg, "p->f()") shouldBe List("B.f:int()")
    }

    "reach the final overrider on the path to the named class and its overrides in the class's subclasses" in {
      val cpg = code("""
          |struct A { virtual int f() { return 1; } };
          |struct B : A { int f() override { return 2; } };
          |struct D : B { using A::f; };
          |struct E : D { int f() override { return 3; } };
          |int call(D *p) { return p->f(); }
          |""".stripMargin)
      callees(cpg, "p->f()") shouldBe List("B.f:int()", "E.f:int()")
    }

    "reach the method the named class inherits, or its final overrider on the path to the named class" in {
      val cpg = code("""
          |struct A { virtual int f() { return 1; } };
          |struct B : A {};
          |struct C : B { int f() override { return 2; } };
          |struct D : C { using B::f; };
          |struct G : B { using B::f; };
          |int viaD(D *p) { return p->f(); }
          |int viaG(G *q) { return q->f(); }
          |""".stripMargin)
      callees(cpg, "p->f()") shouldBe List("C.f:int()")
      callees(cpg, "q->f()") shouldBe List("A.f:int()")
    }

    "reach the final overrider where the named class is a virtual base" in {
      val cpg = code("""
          |struct A { virtual int f() { return 1; } };
          |struct B : virtual A { int f() override { return 2; } };
          |struct C : virtual A {};
          |struct D : B, C { using A::f; };
          |struct M : virtual A {};
          |struct N : M { int f() override { return 3; } };
          |struct G : N { using A::f; };
          |int viaD(D *p) { return p->f(); }
          |int viaG(G *q) { return q->f(); }
          |""".stripMargin)
      callees(cpg, "p->f()") shouldBe List("B.f:int()")
      callees(cpg, "q->f()") shouldBe List("N.f:int()")
    }

    "keep a qualified call static" in {
      val cpg = code("""
          |struct A { virtual int f() { return 1; } };
          |struct B { virtual int f() { return 2; } };
          |struct D : A, B { using A::f; int f() override { return 3; } };
          |int call(D *p) { return p->A::f(); }
          |""".stripMargin)
      inside(cpg.call.codeExact("p->A::f()").l) { case List(call) =>
        call.dispatchType shouldBe DispatchTypes.STATIC_DISPATCH
        call.callee.fullName.l shouldBe List("A.f:int()")
      }
    }
  }

  "The declaration a virtual call names" should {
    def declarations(cpg: Cpg, callCode: String): List[String] =
      cpg.call.codeExact(callCode)._tagViaTaggedByOut.nameExact(CalledDeclarationTag).value.l

    "be tagged where name lookup finds it outside the receiver's class" in {
      val cpg = code("""
          |struct A { virtual int f() { return 1; } virtual int g() { return 1; } };
          |struct B { virtual int f() { return 2; } };
          |struct C : A { int g() override { return 3; } };
          |struct D : A, B { using A::f; };
          |struct E : C {};
          |int call(A *a, C *c, D *d, E *e) { return a->f() + c->g() + d->f() + e->g() + e->f(); }
          |""".stripMargin)
      declarations(cpg, "a->f()") shouldBe empty
      declarations(cpg, "c->g()") shouldBe empty
      declarations(cpg, "d->f()") shouldBe List("A.f:int()")
      declarations(cpg, "e->g()") shouldBe List("C.g:int()")
      declarations(cpg, "e->f()") shouldBe List("A.f:int()")
      cpg.tag.nameExact(CalledDeclarationTag).value.l.sorted shouldBe List("A.f:int()", "C.g:int()")
    }

    "be tagged for a virtual call operator that the receiver's class inherits" in {
      val cpg = code("""
          |struct A { virtual int operator()(int n) { return n; } };
          |struct D : A {};
          |struct E : D { int operator()(int n) override { return n + 1; } };
          |int call(D &d) { return d(1); }
          |""".stripMargin)
      declarations(cpg, "d(1)") shouldBe List("A.():int(int)")
      cpg.call.codeExact("d(1)").callee.fullName.l.sorted shouldBe List("A.():int(int)", "E.():int(int)")
    }

    "be looked up from the receiver's class where the call has none" in {
      val cpg = code("""
          |struct A { virtual int f() { return 1; } };
          |struct B : A { int f() override { return 2; } };
          |struct C : B {};
          |struct D : C {};
          |struct E : D { int f() override { return 3; } };
          |int call(D *p) { return p->f(); }
          |""".stripMargin)
      declarations(cpg, "p->f()") shouldBe List("B.f:int()")
      // a graph in which c2cpg could not record the declaration, as for a binding CDT does not resolve
      val diff = Cpg.newDiffGraphBuilder
      cpg.call.codeExact("p->f()").flatMap(_.outE(EdgeTypes.TAGGED_BY)).foreach(diff.removeEdge)
      DiffGraphApplier.applyDiff(cpg.graph, diff)
      new CppVirtualCallLinker(cpg).createAndApply()
      declarations(cpg, "p->f()") shouldBe empty
      cpg.call.codeExact("p->f()").callee.fullName.l.sorted shouldBe List("B.f:int()", "E.f:int()")
    }
  }

  "A virtual call on the object under construction or destruction" should {
    def callees(cpg: Cpg, methodName: String, callCode: String): List[String] =
      cpg.method.nameExact(methodName).call.codeExact(callCode).callee.fullName.l.sorted

    "reach only the final overriders in the constructor's or destructor's class, and other objects' as usual" in {
      val cpg = code("""
          |struct A { virtual void f() {} };
          |struct D : A {
          |  D(D *o) { this->f(); o->f(); }
          |  ~D() { this->f(); }
          |};
          |struct E : D { void f() override {} };
          |""".stripMargin)
      callees(cpg, "D", "this->f()") shouldBe List("A.f:void()")
      callees(cpg, "D", "o->f()") shouldBe List("A.f:void()", "E.f:void()")
      callees(cpg, "~D", "this->f()") shouldBe List("A.f:void()")
    }

    "reach only the class's own method where the class defines it" in {
      val cpg = code("""
          |struct A { virtual void f() {} };
          |struct D : A {
          |  void f() override {}
          |  D() { this->f(); }
          |  ~D() { this->f(); }
          |};
          |struct E : D { void f() override {} };
          |""".stripMargin)
      callees(cpg, "D", "this->f()") shouldBe List("D.f:void()")
      callees(cpg, "~D", "this->f()") shouldBe List("D.f:void()")
    }
  }

  "A virtual call without `this->` in a member function" should {
    def calls(cpg: Cpg, methodName: String, callCode: String): List[Call] =
      cpg.method.name(methodName).call.codeExact(callCode).l
    def callees(cpg: Cpg, methodName: String, callCode: String): List[String] =
      calls(cpg, methodName, callCode).callee.fullName.l.sorted

    "be a dynamic call through `this` that reaches the overrides in the class's subclasses" in {
      val cpg = code("""
          |struct A { virtual int f() { return 1; } int run() { return f(); } };
          |struct D : A {
          |  int g() { return f() + A::f(); }
          |  int h() { return [this]() { return f(); }(); }
          |};
          |struct E : D { int f() override { return 2; } };
          |struct F : A { int f() override { return 3; } };
          |""".stripMargin)
      inside(calls(cpg, "run", "f()")) { case List(call) =>
        call.dispatchType shouldBe DispatchTypes.DYNAMIC_DISPATCH
        call.methodFullName shouldBe "A.f:int()"
        call.receiver.isIdentifier.name.l shouldBe List("this")
        call.argument.argumentIndex(0).isIdentifier.name.l shouldBe List("this")
      }
      inside(calls(cpg, "g", "f()")) { case List(call) =>
        call.dispatchType shouldBe DispatchTypes.DYNAMIC_DISPATCH
        call.methodFullName shouldBe "D.f:int()"
        call._tagViaTaggedByOut.nameExact(CalledDeclarationTag).value.l shouldBe List("A.f:int()")
      }
      callees(cpg, "run", "f()") shouldBe List("A.f:int()", "E.f:int()", "F.f:int()")
      callees(cpg, "g", "f()") shouldBe List("A.f:int()", "E.f:int()")
      callees(cpg, "<lambda>.*", "f()") shouldBe List("A.f:int()", "E.f:int()")
      inside(calls(cpg, "g", "A::f()")) { case List(call) =>
        call.dispatchType shouldBe DispatchTypes.STATIC_DISPATCH
        call.callee.fullName.l shouldBe List("A.f:int()")
      }
    }

    "reach only the final overriders in the constructor's or destructor's class" in {
      val cpg = code("""
          |struct A { virtual void f() {} };
          |struct D : A {
          |  D() { f(); }
          |  ~D() { f(); }
          |};
          |struct E : D { void f() override {} };
          |""".stripMargin)
      callees(cpg, "D", "f()") shouldBe List("A.f:void()")
      callees(cpg, "~D", "f()") shouldBe List("A.f:void()")
    }
  }

  "An override with a covariant return type" should {
    def callees(cpg: Cpg, callCode: String): List[String] =
      cpg.call.codeExact(callCode).callee.fullName.l.sorted

    "be reached through the class it overrides a method of" in {
      val cpg = code("""
          |struct A { virtual A *copy() { return this; } };
          |struct B : A { B *copy() override { return this; } };
          |A *via(A *a) { return a->copy(); }
          |""".stripMargin)
      callees(cpg, "a->copy()") shouldBe List("A.copy:A*()", "B.copy:B*()")
    }

    "be a final overrider through a virtual base that several bases share" in {
      val cpg = code("""
          |struct A { virtual A *copy() { return this; } };
          |struct B : virtual A { B *copy() override { return this; } };
          |struct C : virtual A {};
          |struct D : B, C {};
          |A *via(C *c) { return c->copy(); }
          |""".stripMargin)
      callees(cpg, "c->copy()") shouldBe List("A.copy:A*()", "B.copy:B*()")
    }
  }

  "A virtual call of a pure virtual function" should {
    def callees(cpg: Cpg, callCode: String): List[String] =
      cpg.call.codeExact(callCode).callee.fullName.l.sorted

    "reach only the overrides where there are any" in {
      val cpg = code("""
          |struct A { virtual int f() = 0; };
          |struct B : A { int f() override { return 1; } };
          |struct D : A {};
          |struct E : D { int f() override { return 2; } };
          |int via(A *a, D *d) { return a->f() + d->f(); }
          |""".stripMargin)
      callees(cpg, "a->f()") shouldBe List("B.f:int()", "E.f:int()")
      callees(cpg, "d->f()") shouldBe List("E.f:int()")
    }

    "reach the pure virtual function where it has no override" in {
      val cpg = code("""
          |struct A { virtual int f() = 0; };
          |struct D : A {};
          |int via(A *a, D *d) { return a->f() + d->f(); }
          |""".stripMargin)
      callees(cpg, "a->f()") shouldBe List("A.f:int()")
      callees(cpg, "d->f()") shouldBe List("A.f:int()")
    }
  }

  "The methods a method overrides" should {
    def overridden(cpg: Cpg, methodFullName: String): List[String] =
      cpg.method.fullNameExact(methodFullName)._tagViaTaggedByOut.nameExact(OverriddenMethodTag).value.l.sorted

    "be tagged with each method CDT finds it overrides, whatever the return type" in {
      val cpg = code("""
          |struct A { virtual A *copy() { return this; } virtual int f() { return 1; } int g() { return 1; } };
          |struct B : A { B *copy() override { return this; } int g() { return 2; } };
          |struct C : B { C *copy() override { return this; } int f() override { return 3; } };
          |""".stripMargin)
      overridden(cpg, "A.copy:A*()") shouldBe empty
      overridden(cpg, "B.copy:B*()") shouldBe List("A.copy:A*()")
      overridden(cpg, "C.copy:C*()") shouldBe List("A.copy:A*()", "B.copy:B*()")
      overridden(cpg, "C.f:int()") shouldBe List("A.f:int()")
      overridden(cpg, "B.g:int()") shouldBe empty
    }

    "leave out a method whose ref-qualifier differs" in {
      val cpg = code("""
          |struct A { virtual int f() & { return 1; } virtual int g() & { return 1; } };
          |struct E : A { int f() && { return 2; } int g() & override { return 2; } };
          |""".stripMargin)
      overridden(cpg, "E.f:int()") shouldBe empty
      overridden(cpg, "E.g:int()") shouldBe List("A.g:int()")
    }

    "name the member of the class template for a member of its instance" in {
      val cpg = code("""
          |template <class T> struct A { virtual T f(T i) { return i; } };
          |struct D : A<int> {};
          |struct E : D { int f(int i) override { return i + 1; } };
          |""".stripMargin)
      overridden(cpg, "E.f:int(int)") shouldBe List("A.f:T(T)")
    }
  }

  "A call through a function pointer" should {
    "keep the callees the dynamic call linker gives it" in {
      val cpg = code(
        """
          |void f(int n) {}
          |void g(int n) {}
          |struct S { void (*cb)(int); };
          |void use(int c, struct S *s, void (*fp)(int)) {
          |  (c ? f : g)(1);
          |  (c ? &f : &g)(2);
          |  fp(3);
          |  s->cb(4);
          |}
          |""".stripMargin,
        "use.c"
      )
      cpg.call.codeExact("(c ? f : g)(1)", "(c ? &f : &g)(2)", "fp(3)", "s->cb(4)").dispatchType.toSet shouldBe
        Set(DispatchTypes.DYNAMIC_DISPATCH)
      cpg.call.codeExact("(c ? f : g)(1)").callee.fullName.l.sorted shouldBe List("f", "g")
      cpg.call.codeExact("(c ? &f : &g)(2)").callee.fullName.l.sorted shouldBe List("f", "g")
      cpg.call.codeExact("fp(3)").callee.l shouldBe empty
      cpg.call.codeExact("s->cb(4)").callee.l shouldBe empty
      Overlays.appliedOverlays(cpg) should contain(CPostProcessing.overlayName)
    }
  }
}
