package io.joern.csharpsrc2cpg.testfixtures

import io.joern.csharpsrc2cpg.utils.DependencyDownloader
import io.joern.csharpsrc2cpg.utils.DependencyDownloader.NuGetEndpoints
import io.joern.x2cpg.testfixtures.LocalHttpServer

/** Points the dependency download of the C# frontend to a local server for the duration of a body. */
object OfflineNuGet {

  def using[T](server: LocalHttpServer)(body: => T): T = {
    val endpoints = NuGetEndpoints(server.urlFor("/v3-flatcontainer"), server.urlFor("/api/v2"))
    DependencyDownloader.endpointsOverride.withValue(Some(endpoints))(body)
  }

  /** Like [[using]], with a server that does not know any package: every download fails with a 404. */
  def withoutPackages[T](body: => T): T = LocalHttpServer.using(server => using(server)(body))
}
