package io.joern.x2cpg.utils

import scopt.{OParser, OptionParser}

/** Single source of truth for the Joern version, and for the `--version` option of all Joern command line tools.
  *
  * Add [[JoernVersion.parserOptions]] to an [[scopt.OParser]] based tool, or extend [[JoernOptionParser]] for an
  * [[scopt.OptionParser]] based tool.
  */
object JoernVersion {

  /** Shown if no version is available, e.g. when running from compiled classes instead of the packaged jars. */
  val UnknownVersion: String = "unknown (local build)"

  /** The `Implementation-Version` of the jar manifest. Only available for packaged jars.
    *
    * Only use this if the absence of a version must stay distinguishable, e.g. for the semantic version of a SARIF
    * report. Everything else should use [[version]].
    */
  def implementationVersion: Option[String] = Option(getClass.getPackage.getImplementationVersion)

  def version: String = implementationVersion.getOrElse(UnknownVersion)

  /** The text printed by `--version`, e.g. `joern 4.0.123`. */
  def banner: String = s"joern $version"

  private[utils] val OptionName: String = "version"
  private[utils] val OptionText: String = "print the Joern version and exit"

  /** The version banner as header text, and the `--version` option that prints it and exits. */
  def parserOptions[C]: OParser[Unit, C] = {
    val builder = OParser.builder[C]
    OParser.sequence(builder.head(banner), builder.version(OptionName).text(OptionText))
  }
}

/** Base class for [[scopt.OptionParser]]s of Joern command line tools. Adds the `--version` option.
  *
  * The tool description must be given as `description` rather than via `head`, since everything given via `head` is
  * part of the `--version` output as well.
  */
abstract class JoernOptionParser[C](programName: String, description: String = "")
    extends OptionParser[C](programName) {
  head(JoernVersion.banner)
  if (description.nonEmpty) note(description)
  version(JoernVersion.OptionName).text(JoernVersion.OptionText)
}
