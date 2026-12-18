package io.shiftleft.semanticcpg.utils

import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

class SecureXmlParsingTests extends AnyWordSpec with Matchers {

  "SecureXmlParsing.parseXml" should {

    "parse XML without a document type declaration" in {
      val xml = "<configuration><property><name>key</name><value>value</value></property></configuration>"

      SecureXmlParsing.parseXml(xml).map(_.label) shouldBe Some("configuration")
    }

    "reject XML with a document type declaration" in {
      val xml = """<?xml version="1.0"?>
                  |<!DOCTYPE configuration [
                  |  <!ENTITY xxe SYSTEM "file:///etc/passwd">
                  |]>
                  |<configuration>&xxe;</configuration>""".stripMargin

      SecureXmlParsing.parseXml(xml) shouldBe None
    }
  }
}
