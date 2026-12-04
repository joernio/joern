package io.joern.x2cpg.testfixtures

import com.sun.net.httpserver.{HttpExchange, HttpHandler, HttpServer}

import java.net.{InetAddress, InetSocketAddress}
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.AtomicInteger
import scala.jdk.CollectionConverters.*

/** A minimal in-process HTTP server bound to the loopback interface. It lets tests exercise code that downloads
  * artifacts without depending on external services (which are rate limited and flaky on CI).
  *
  * {{{
  *   LocalHttpServer.using { server =>
  *     server.serve("/lib.jar", LocalHttpServer.Response.Ok(bytes))
  *     val url = server.urlFor("/lib.jar")
  *   }
  * }}}
  */
final class LocalHttpServer private () extends AutoCloseable {
  import LocalHttpServer.*

  private val server = HttpServer.create(new InetSocketAddress(InetAddress.getLoopbackAddress, 0), 0)

  private val routes   = new ConcurrentHashMap[String, Route]()
  private val requests = new ConcurrentHashMap[String, AtomicInteger]()

  server.createContext(
    "/",
    new HttpHandler {
      override def handle(exchange: HttpExchange): Unit = {
        val path = exchange.getRequestURI.getPath
        requests.computeIfAbsent(path, _ => new AtomicInteger()).incrementAndGet()
        val response = Option(routes.get(path)).map(_.next()).getOrElse(Response.Status(404))
        response match {
          case Response.Ok(body) =>
            exchange.sendResponseHeaders(200, body.length.toLong)
            exchange.getResponseBody.write(body)
          case Response.Status(code) =>
            exchange.sendResponseHeaders(code, -1)
        }
        exchange.close()
      }
    }
  )
  server.start()

  /** Registers `responses` for `path`. They are returned in order, one per request; the last one repeats. */
  def serve(path: String, responses: Response*): Unit = {
    require(responses.nonEmpty, "at least one response is required")
    routes.put(path, new Route(responses.toVector))
  }

  def urlFor(path: String): String =
    s"http://${InetAddress.getLoopbackAddress.getHostAddress}:${server.getAddress.getPort}$path"

  /** Number of requests received for `path`, including ones answered with an error status. */
  def requestCount(path: String): Int = Option(requests.get(path)).map(_.get()).getOrElse(0)

  override def close(): Unit = server.stop(0)
}

object LocalHttpServer {

  sealed trait Response
  object Response {
    case class Ok(body: Array[Byte]) extends Response
    case class Status(code: Int)     extends Response
  }

  private class Route(responses: Vector[Response]) {
    private val position = new AtomicInteger(0)

    def next(): Response = responses(math.min(position.getAndIncrement(), responses.size - 1))
  }

  def using[T](f: LocalHttpServer => T): T = {
    val server = new LocalHttpServer()
    try f(server)
    finally server.close()
  }
}
