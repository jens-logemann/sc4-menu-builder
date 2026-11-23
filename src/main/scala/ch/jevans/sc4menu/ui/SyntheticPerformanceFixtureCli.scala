package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.perf.{SyntheticPerformanceFixture, SyntheticPerformanceFixtureOptions}

import java.nio.file.Path

object SyntheticPerformanceFixtureCli:
  def main(args: Array[String]): Unit =
    val options = SyntheticPerformanceFixtureCliOptions.parse(args.toVector)
    SyntheticPerformanceFixture.create(options.toFixtureOptions) match
      case Left(message) =>
        System.err.println(s"Could not create synthetic performance fixture: $message")
        sys.exit(2)
      case Right(fixture) =>
        println(s"Synthetic performance fixture: ${fixture.root}")
        println(s"Plugins: ${fixture.pluginsFolder}")
        println(s"Game data: ${fixture.gameDataFolder}")
        println(s"Locale DAT: ${fixture.localeDatFile}")
        println(s"Output: ${fixture.outputFolder}")
        println(s"Canonical tree source: ${fixture.canonicalTreeSourceFolder}")
        println(s"Plugin packages: ${fixture.pluginPackages}")
        println(s"Building entries: ${fixture.buildingEntries}")
        println(s"Submenu buttons: ${fixture.submenuButtons}")
        if fixture.overrideEntries > 0 || fixture.corruptPackages > 0 || fixture.notInstalledPatchTargets > 0 then
          println(s"Override entries: ${fixture.overrideEntries}")
          println(s"Inherited entries: ${fixture.inheritedEntries}")
          println(s"Split-resource entries: ${fixture.splitResourceEntries}")
          println(s"Disabled packages: ${fixture.disabledPackages}")
          println(s"Corrupt packages: ${fixture.corruptPackages}")
          println(s"Not-installed patch targets: ${fixture.notInstalledPatchTargets}")

private final case class SyntheticPerformanceFixtureCliOptions(
    root: Path,
    packageCount: Int,
    entriesPerPackage: Int,
    menuCount: Int,
    includeMessyCases: Boolean
):
  def toFixtureOptions: SyntheticPerformanceFixtureOptions =
    SyntheticPerformanceFixtureOptions(
      root = root,
      packageCount = packageCount,
      entriesPerPackage = entriesPerPackage,
      menuCount = menuCount,
      includeMessyCases = includeMessyCases
    )

private object SyntheticPerformanceFixtureCliOptions:
  def parse(args: Vector[String]): SyntheticPerformanceFixtureCliOptions =
    args.foldLeft(default):
      case (options, arg) =>
        arg match
          case value if value.startsWith("--root=") =>
            options.copy(root = Path.of(value.stripPrefix("--root=")))
          case value if value.startsWith("--packages=") =>
            options.copy(packageCount = positiveInt(value.stripPrefix("--packages="), options.packageCount))
          case value if value.startsWith("--entries-per-package=") =>
            options.copy(entriesPerPackage = positiveInt(value.stripPrefix("--entries-per-package="), options.entriesPerPackage))
          case value if value.startsWith("--menus=") =>
            options.copy(menuCount = positiveInt(value.stripPrefix("--menus="), options.menuCount))
          case "--messy" | "--include-messy-cases" =>
            options.copy(includeMessyCases = true)
          case _ =>
            options

  private val default: SyntheticPerformanceFixtureCliOptions =
    SyntheticPerformanceFixtureCliOptions(
      root = Path.of("synthetic-performance-fixture"),
      packageCount = 24,
      entriesPerPackage = 24,
      menuCount = 4,
      includeMessyCases = false
    )

  private def positiveInt(value: String, fallback: Int): Int =
    value.toIntOption.filter(_ > 0).getOrElse(fallback)
