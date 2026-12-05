package io.joern.x2cpg.testfixtures

import java.net.{HttpURLConnection, URI}
import scala.util.Try

/** Probes whether a public service answers, so that tests which genuinely need it can be canceled instead of failing
  * when the service is down or rate limiting the CI runner.
  */
object ReachableUrl {

  def isReachable(url: String, timeoutMillis: Int = 10000): Boolean = Try {
    val connection = URI(url).toURL.openConnection().asInstanceOf[HttpURLConnection]
    try {
      connection.setRequestMethod("HEAD")
      connection.setConnectTimeout(timeoutMillis)
      connection.setReadTimeout(timeoutMillis)
      connection.getResponseCode < 400
    } finally {
      connection.disconnect()
    }
  }.getOrElse(false)
}
