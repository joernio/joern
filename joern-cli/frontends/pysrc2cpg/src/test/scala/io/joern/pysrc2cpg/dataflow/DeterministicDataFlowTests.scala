package io.joern.pysrc2cpg.dataflow

import io.joern.dataflowengineoss.language.*
import io.joern.dataflowengineoss.queryengine.EngineContext
import io.joern.pysrc2cpg.testfixtures.PySrc2CpgFixture
import io.shiftleft.semanticcpg.language.*

class DeterministicDataFlowTests extends PySrc2CpgFixture(withOssDataflow = true) {

  "reachableByDetailed on loops and mutually recursive callees" should {
    "return the same paths on every run, independent of task scheduling" in {
      val cpg = code("""
          |def update(r, v):
          |    r.cookies = v
          |    return r
          |
          |def env_proxies(r, u):
          |    p = update(r, os.environ.get("P"))
          |    return merge(p, u)
          |
          |def merge(a, b):
          |    if b:
          |        a = update(a, b)
          |    return a
          |
          |def redirect(r, n):
          |    if n > 0:
          |        return send(r, n - 1)
          |    return r
          |
          |def send(r, n):
          |    while True:
          |        r = update(r, os.environ.get("A"))
          |        p = env_proxies(r, r.url)
          |        q = merge(p, r.headers)
          |        r = redirect(q, n)
          |        if r.url:
          |            break
          |    return r
          |
          |def get(u):
          |    return send(Request(u), 3)
          |
          |def main():
          |    resp = get(os.environ.get("U"))
          |    sink(resp.url)
          |    sink(resp.cookies)
          |    sink(get(resp.url))
          |""".stripMargin)

      given EngineContext = EngineContext()
      val results         = (1 to 300).map { _ =>
        cpg
          .call("sink")
          .argument
          .reachableByDetailed(cpg.call.code("os.environ.get.*"))
          .map(_.path.map(_.node.id.toString).mkString("-"))
          .toList
          .sorted
      }
      results.distinct.size shouldBe 1
    }
  }
}
