package io.joern.scanners.php

import io.joern.console.scan.*
import io.joern.suites.PHPQueryTestSuite
import io.shiftleft.codepropertygraph.generated.Cpg
import io.shiftleft.codepropertygraph.generated.nodes
import io.shiftleft.semanticcpg.language.*

class SQLInjectionTests extends PHPQueryTestSuite(SQLInjection) {

  private def evidence(testCpg: Cpg): List[String] = {
    val query = queryBundle.shellExec()
    query(testCpg)
      .flatMap(_.evidence)
      .collect { case call: nodes.Call => call.code }
      .toList
      .distinct
  }

  "the `php-sql-injection` query" when {
    "flags request input passed to a receiver-qualified query call" in {
      val testCpg = code("""<?php
          |$input = $_GET["username"];
          |$pdo->query($input);
          |""".stripMargin)
      evidence(testCpg) shouldBe List("$_GET[\"username\"]")
    }

    "ignores request input used only as the query receiver" in {
      val testCpg = code("""<?php
          |$input = $_GET["username"];
          |$input->query("SELECT 1");
          |""".stripMargin)
      evidence(testCpg) shouldBe List()
    }

    "ignores an unqualified query call" in {
      val testCpg = code("""<?php
          |$input = $_GET["username"];
          |query($input);
          |""".stripMargin)
      evidence(testCpg) shouldBe List()
    }

    "ignores request-free input passed to a query call" in {
      val testCpg = code("""<?php
          |$input = "safe";
          |$pdo->query($input);
          |""".stripMargin)
      evidence(testCpg) shouldBe List()
    }
  }
}
