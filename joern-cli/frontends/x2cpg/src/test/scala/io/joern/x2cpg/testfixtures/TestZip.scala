package io.joern.x2cpg.testfixtures

import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets
import java.util.zip.{ZipEntry, ZipOutputStream}

/** Builds small in-memory zip archives (`zip`, `nupkg`, ...) for tests that need to serve a package. */
object TestZip {

  /** @param entries
    *   pairs of the path within the archive and the content of the file, in archive order.
    */
  def build(entries: (String, Array[Byte])*): Array[Byte] = {
    val bytes = new ByteArrayOutputStream()
    val zip   = new ZipOutputStream(bytes)
    try {
      entries.foreach { case (name, content) =>
        zip.putNextEntry(new ZipEntry(name))
        zip.write(content)
        zip.closeEntry()
      }
    } finally {
      zip.close()
    }
    bytes.toByteArray
  }

  /** Like [[build]], for text files. */
  def buildText(entries: (String, String)*): Array[Byte] =
    build(entries.map { case (name, content) => name -> content.getBytes(StandardCharsets.UTF_8) }*)
}
