package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfig
import java.nio.file.Path

private[ui] object DiagnosticScanInputs:
  private def explicitRoot(args: Vector[String], allowedOptions: Set[String]): Option[Path] =
    val unknown = args.filter(value => value.startsWith("--") && !allowedOptions.contains(value))
    require(unknown.isEmpty, s"Unknown option: ${unknown.mkString(", ")}")
    val roots = args.filterNot(allowedOptions.contains)
    require(roots.size <= 1, "Provide at most one quoted source folder.")
    require(roots.forall(_.nonEmpty), "Source folder must not be empty.")
    roots.headOption.map(Path.of(_))

  def pluginsRoot(args: Vector[String], config: AppConfig, allowedOptions: Set[String] = Set.empty): Path =
    explicitRoot(args, allowedOptions).getOrElse(config.pluginsFolder)

  def canonicalRoot(args: Vector[String], config: AppConfig): Path =
    explicitRoot(args, Set.empty).orElse(config.canonicalTreeSourceFolder).getOrElse(
      throw IllegalArgumentException("Provide a canonical source folder or configure one in Settings.")
    )
