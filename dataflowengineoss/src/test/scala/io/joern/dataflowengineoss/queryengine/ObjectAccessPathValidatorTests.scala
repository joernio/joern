package io.joern.dataflowengineoss.queryengine

import io.shiftleft.codepropertygraph.generated.nodes.*
import io.shiftleft.codepropertygraph.generated.{DiffGraphBuilder, EdgeTypes, Operators}
import io.shiftleft.semanticcpg.accesspath.{AccessPath, ConstantAccess, Elements}
import io.shiftleft.semanticcpg.language.*
import io.shiftleft.semanticcpg.testing.MockCpg
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

class ObjectAccessPathValidatorTests extends AnyWordSpec with Matchers {

  private def pathAcrossMethod(writeField: String, readField: String): Vector[PathElement] = {
    val cpg = MockCpg().withCustom { (diffGraph, _) =>
      val method = NewMethod().name("reader").fullName("reader")
      val param  = NewMethodParameterIn().name("this").index(0).order(1)
      diffGraph.addNode(method)
      diffGraph.addNode(param)
      diffGraph.addEdge(method, param, EdgeTypes.AST)

      val write = addFieldAccess(diffGraph, "b", writeField)

      val receiver = NewIdentifier().name("b").code("b")
      diffGraph.addNode(receiver)

      val read = addFieldAccess(diffGraph, "this", readField)
      diffGraph.addEdge(method, read, EdgeTypes.CONTAINS)
    }.cpg

    Vector(
      PathElement(cpg.call.codeExact(s"b.$writeField").head),
      PathElement(cpg.identifier.nameExact("b").head),
      PathElement(cpg.parameter.nameExact("this").head),
      PathElement(cpg.call.codeExact(s"this.$readField").head)
    )
  }

  private def addFieldAccess(diffGraph: DiffGraphBuilder, baseName: String, fieldName: String): NewCall = {
    val call  = NewCall().name(Operators.fieldAccess).code(s"$baseName.$fieldName")
    val base  = NewIdentifier().name(baseName).code(baseName).argumentIndex(1)
    val field = NewFieldIdentifier().canonicalName(fieldName).argumentIndex(2)
    diffGraph.addNode(call)
    diffGraph.addNode(base)
    diffGraph.addNode(field)
    diffGraph.addEdge(call, base, EdgeTypes.ARGUMENT)
    diffGraph.addEdge(call, field, EdgeTypes.ARGUMENT)
    call
  }

  private def accessPath(elements: ConstantAccess*): AccessPath = {
    new AccessPath(Elements.normalized(elements), Nil)
  }

  "ObjectAccessPathValidator" should {

    "reject disjoint field accesses across a method boundary" in {
      ObjectAccessPathValidator.hasDisjointAccess(pathAcrossMethod("val", "safe")) shouldBe true
    }

    "accept the same field access across a method boundary" in {
      ObjectAccessPathValidator.hasDisjointAccess(pathAcrossMethod("val", "val")) shouldBe false
    }

    "treat exact and nested access paths as overlapping" in {
      val innerVal = accessPath(ConstantAccess("inner"), ConstantAccess("val"))
      val inner    = accessPath(ConstantAccess("inner"))
      val value    = accessPath(ConstantAccess("val"))
      val safe     = accessPath(ConstantAccess("safe"))

      ObjectAccessPathValidator.accessPathsOverlap(value, value) shouldBe true
      ObjectAccessPathValidator.accessPathsOverlap(innerVal, inner) shouldBe true
      ObjectAccessPathValidator.accessPathsOverlap(inner, innerVal) shouldBe true
      ObjectAccessPathValidator.accessPathsOverlap(value, safe) shouldBe false
    }
  }
}
