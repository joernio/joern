package io.joern.dataflowengineoss.queryengine

import io.shiftleft.codepropertygraph.generated.nodes.*
import io.shiftleft.codepropertygraph.generated.{DiffGraphBuilder, EdgeTypes, Operators}
import io.shiftleft.semanticcpg.accesspath.{AccessPath, ConstantAccess, Elements}
import io.shiftleft.semanticcpg.language.*
import io.shiftleft.semanticcpg.testing.MockCpg
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

class ObjectAccessPathTests extends AnyWordSpec with Matchers {

  private def cpgWithRead(readField: String) = {
    MockCpg().withCustom { (diffGraph, _) =>
      val method = NewMethod().name("reader").fullName("reader")
      val param  = NewMethodParameterIn().name("this").index(0).order(1)
      diffGraph.addNode(method)
      diffGraph.addNode(param)
      diffGraph.addEdge(method, param, EdgeTypes.AST)

      val read = addFieldAccess(diffGraph, "this", readField)
      diffGraph.addEdge(method, read, EdgeTypes.CONTAINS)
    }.cpg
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

  "ObjectAccessPath" should {

    "read the field path through which a parameter is used" in {
      val cpg  = cpgWithRead("safe")
      val path =
        Vector(PathElement(cpg.parameter.nameExact("this").head), PathElement(cpg.call.codeExact("this.safe").head))
      ObjectAccessPath.readAccessPath(path) shouldBe Some(accessPath(ConstantAccess("safe")))
    }

    "identify field writes without treating field reads as writes" in {
      val cpg = MockCpg().withCustom { (diffGraph, _) =>
        val assignment = NewCall().name(Operators.assignment).code("b.safe = x")
        diffGraph.addNode(assignment)
        val write = addFieldAccess(diffGraph, "b", "safe")
        write.argumentIndex(1)
        diffGraph.addEdge(assignment, write, EdgeTypes.AST)
        diffGraph.addEdge(assignment, write, EdgeTypes.ARGUMENT)
        addFieldAccess(diffGraph, "b", "val")
      }.cpg

      val assignment  = cpg.call.nameExact(Operators.assignment).head
      val writeTarget = cpg.call.codeExact("b.safe").head
      val read        = cpg.call.codeExact("b.val").head

      ObjectAccessPath.writeAccessPathOf(assignment) shouldBe Some(accessPath(ConstantAccess("safe")))
      ObjectAccessPath.writeAccessPathOf(writeTarget) shouldBe Some(accessPath(ConstantAccess("safe")))
      ObjectAccessPath.writeAccessPathOf(read) shouldBe None
    }

    "prefix a callee read path with a member-access sink argument path" in {
      val cpg = MockCpg().withCustom { (diffGraph, _) =>
        addFieldAccess(diffGraph, "h", "config")
      }.cpg

      val sink = cpg.call.codeExact("h.config").head
      ObjectAccessPath.accessPathInSinkFrame(accessPath(ConstantAccess("url")), sink) shouldBe
        Some(accessPath(ConstantAccess("config"), ConstantAccess("url")))
    }

    "ignore member accesses that are not based on the parameter" in {
      val cpg = MockCpg().withCustom { (diffGraph, _) =>
        val method = NewMethod().name("reader").fullName("reader")
        val param  = NewMethodParameterIn().name("this").index(0).order(1)
        diffGraph.addNode(method)
        diffGraph.addNode(param)
        diffGraph.addEdge(method, param, EdgeTypes.AST)

        val intermediateRead = addFieldAccess(diffGraph, "other", "intermediate")
        val parameterRead    = addFieldAccess(diffGraph, "this", "safe")
        diffGraph.addEdge(method, intermediateRead, EdgeTypes.CONTAINS)
        diffGraph.addEdge(method, parameterRead, EdgeTypes.CONTAINS)
      }.cpg

      val path = Vector(
        PathElement(cpg.parameter.nameExact("this").head),
        PathElement(cpg.call.codeExact("other.intermediate").head),
        PathElement(cpg.call.codeExact("this.safe").head)
      )
      ObjectAccessPath.readAccessPath(path) shouldBe Some(accessPath(ConstantAccess("safe")))
    }

    "use structural equality and hash codes" in {
      val first  = accessPath(ConstantAccess("config"), ConstantAccess("url"))
      val second = accessPath(ConstantAccess("config"), ConstantAccess("url"))
      first shouldBe second
      first.hashCode shouldBe second.hashCode
    }

    "treat exact and nested access paths as overlapping" in {
      val innerVal = accessPath(ConstantAccess("inner"), ConstantAccess("val"))
      val inner    = accessPath(ConstantAccess("inner"))
      val value    = accessPath(ConstantAccess("val"))
      val safe     = accessPath(ConstantAccess("safe"))

      ObjectAccessPath.accessPathsOverlap(value, value) shouldBe true
      ObjectAccessPath.accessPathsOverlap(innerVal, inner) shouldBe true
      ObjectAccessPath.accessPathsOverlap(inner, innerVal) shouldBe true
      ObjectAccessPath.accessPathsOverlap(value, safe) shouldBe false
    }
  }
}
