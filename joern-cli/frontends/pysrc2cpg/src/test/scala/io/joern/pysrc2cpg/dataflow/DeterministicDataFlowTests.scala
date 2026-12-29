package io.joern.pysrc2cpg.dataflow

import io.joern.dataflowengineoss.language.*
import io.joern.dataflowengineoss.queryengine.EngineContext
import io.joern.pysrc2cpg.testfixtures.PySrc2CpgFixture
import io.shiftleft.semanticcpg.language.*

class DeterministicDataFlowTests extends PySrc2CpgFixture(withOssDataflow = true) {

  "reachableByDetailed on loops and mutually recursive callees" should {
    "return the same paths on every run, independent of task scheduling" in {
      val cpg = code("""
          |def netrc_from_env():
          |    netrc_env = os.environ.get("")
          |    netrc_path = Path(netrc_env)
          |    return netrc_path
          |
          |def proxies_from_env():
          |    netrc_obj = netrc_from_env()
          |    stripped = ""
          |    ret = {}
          |    for proto in stripped.items():
          |        if netrc_obj:
          |            password = netrc_obj.authenticators()
          |            auth = BasicAuth(password)
          |        ret[proto] = ProxyInfo(auth)
          |    return ret
          |
          |class ClientSession:
          |    def _request(self):
          |        with timer:
          |            while True:
          |                if cookies is not None:
          |                    load(filter_cookies(url))
          |                if proxy is not None:
          |                    proxy = URL(proxy)
          |                elif self._trust_env:
          |                    for scheme in proxies_from_env().items():
          |                        if scheme == url.scheme:
          |                            break
          |                update_cookies(resp.cookies, resp.url)
          |                trace.send_request_redirect(url, resp)
          |
          |class CookieJar():
          |    def update_cookies(self, cookies, response_url) -> None:
          |        for cookie in cookies:
          |            if not someFunc(cookie):
          |                print("")
          |            domain = cookie["domain"]
          |            cookie["domain"] = domain
          |            path = response_url.path
          |            cookie["path"] = path
          |""".stripMargin)

      given EngineContext = EngineContext()
      val results         = (1 to 150).map { _ =>
        cpg.call
          .name("update_cookies")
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
