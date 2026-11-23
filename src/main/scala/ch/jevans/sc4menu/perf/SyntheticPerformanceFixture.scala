package ch.jevans.sc4menu.perf

import ch.jevans.sc4menu.dbpf.{
  DbpfCohortPatch,
  DbpfExemplarResource,
  DbpfLTextResource,
  DbpfPackageWriter,
  DbpfPngResource,
  DbpfWritableEntry,
  DbpfWritableProperty
}
import ch.jevans.sc4menu.menu.{GeneratedMenuButton, GeneratedMenuButtonReservations, GeneratedMenuButtonSpec}
import ch.jevans.sc4menu.model.{ExemplarTypes, GeneratedPatchIds, OccupantGroupIds, Sc4SubmenuProperties, TgiKey, TopLevelMenuIds}

import java.awt.{Color, RenderingHints}
import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import javax.imageio.ImageIO
import scala.util.control.NonFatal
import scala.util.Using

final case class SyntheticPerformanceFixtureOptions(
    root: Path,
    packageCount: Int = 24,
    entriesPerPackage: Int = 24,
    menuCount: Int = 4,
    includeMessyCases: Boolean = false
):
  def normalized: SyntheticPerformanceFixtureOptions =
    copy(
      packageCount = math.max(1, packageCount),
      entriesPerPackage = math.max(1, entriesPerPackage),
      menuCount = math.max(1, menuCount)
    )

final case class SyntheticPerformanceFixture(
    root: Path,
    pluginsFolder: Path,
    gameDataFolder: Path,
    localeDatFile: Path,
    outputFolder: Path,
    canonicalTreeSourceFolder: Path,
    pluginPackages: Int,
    buildingEntries: Int,
    submenuButtons: Int,
    overrideEntries: Int = 0,
    inheritedEntries: Int = 0,
    splitResourceEntries: Int = 0,
    disabledPackages: Int = 0,
    corruptPackages: Int = 0,
    notInstalledPatchTargets: Int = 0
):
  def cliArguments: Vector[String] =
    Vector(
      s"--plugins=$pluginsFolder",
      s"--game-data=$gameDataFolder",
      s"--locale=$localeDatFile",
      s"--output=$outputFolder",
      s"--canonical-tree=$canonicalTreeSourceFolder"
    )

object SyntheticPerformanceFixture:
  private val BuildingGroupBase = 0x61000000
  private val BuildingInstanceBase = 0x71000000
  private val NameGroup = GeneratedPatchIds.GeneratedResourceGroupId
  private val DescriptionGroup = 0x53434d43
  private val MessyGroupBase = 0x62000000
  private val MessyInstanceBase = 0x72000000
  private val MessyPatchInstance = 0x7f000001

  private final case class SyntheticBuildingSpec(
      targetTgi: TgiKey,
      name: String,
      nameTgi: TgiKey,
      descriptionTgi: TgiKey,
      iconTgi: TgiKey,
      parentButton: GeneratedMenuButton,
      itemOrder: Int,
      plopCost: Int,
      lotResourceKey: Int,
      parent: TgiKey = TgiKey(0, 0, 0),
      propertiesFromParent: Boolean = false
  )

  private final case class MessyWrites(
      writeResults: Vector[Either[String, ?]],
      pluginPackages: Int,
      buildingEntries: Int,
      overrideEntries: Int,
      inheritedEntries: Int,
      splitResourceEntries: Int,
      disabledPackages: Int,
      corruptPackages: Int,
      notInstalledPatchTargets: Int
  )

  private object MessyWrites:
    val empty: MessyWrites =
      MessyWrites(Vector.empty, 0, 0, 0, 0, 0, 0, 0, 0)

  def create(options: SyntheticPerformanceFixtureOptions): Either[String, SyntheticPerformanceFixture] =
    val normalized = options.normalized
    val root = normalized.root.toAbsolutePath.normalize()
    try
      if Files.exists(root) && Using.resource(Files.list(root))(_.findAny().isPresent) then
        Left(s"Synthetic fixture root already exists and is not empty: $root")
      else
        val plugins = root.resolve("Plugins")
        val game = root.resolve("Game")
        val locale = game.resolve("English").resolve("SimCityLocale.dat")
        val output = plugins.resolve("899-submenus").resolve("zz_sc4-menu-builder")
        val canonicalTree = root.resolve("CanonicalTree").resolve("scoty_Submenus_Gen")
        Vector(plugins, game.resolve("English"), output, canonicalTree).foreach(Files.createDirectories(_))

        val iconStrip = iconStripPng()
        writeCoreFiles(game, locale, iconStrip).flatMap { _ =>
          val buttons = syntheticButtons(normalized, iconStrip)
          writeButtonPackage(plugins, buttons).flatMap { _ =>
            writeBuildingPackages(plugins, normalized, buttons, iconStrip).flatMap { _ =>
              val messy = writeMessyPackages(plugins, normalized, buttons, iconStrip)
              firstError(messy.writeResults) match
                case Some(message) => Left(message)
                case None =>
                  Right(
                    SyntheticPerformanceFixture(
                      root = root,
                      pluginsFolder = plugins,
                      gameDataFolder = game,
                      localeDatFile = locale,
                      outputFolder = output,
                      canonicalTreeSourceFolder = canonicalTree,
                      pluginPackages = normalized.packageCount + 1 + messy.pluginPackages,
                      buildingEntries = normalized.packageCount * normalized.entriesPerPackage + messy.buildingEntries,
                      submenuButtons = normalized.menuCount,
                      overrideEntries = messy.overrideEntries,
                      inheritedEntries = messy.inheritedEntries,
                      splitResourceEntries = messy.splitResourceEntries,
                      disabledPackages = messy.disabledPackages,
                      corruptPackages = messy.corruptPackages,
                      notInstalledPatchTargets = messy.notInstalledPatchTargets
                    )
                  )
            }
          }
        }
    catch case NonFatal(error) =>
      Left(Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.getClass.getSimpleName))

  private def writeCoreFiles(game: Path, locale: Path, iconStrip: Array[Byte]): Either[String, Unit] =
    val coreWrites =
      (1 to 5).toVector.map { index =>
        val path = game.resolve(s"SimCity_$index.dat")
        DbpfPackageWriter.write(
          path,
          Vector(
            DbpfWritableEntry.LText(DbpfLTextResource(TgiKey(TgiKey.LTextType, 0x51000000 + index, 0x52000000 + index), s"Synthetic Core $index")),
            DbpfWritableEntry.Png(DbpfPngResource(TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x53000000 + index), iconStrip))
          )
        )
      }
    firstError(coreWrites).orElse(
      DbpfPackageWriter
        .write(locale, Vector(DbpfWritableEntry.LText(DbpfLTextResource(TgiKey(TgiKey.LTextType, 0x54000000, 0x54000001), "Synthetic Locale"))))
        .left
        .toOption
    ) match
      case Some(message) => Left(message)
      case None          => Right(())

  private def syntheticButtons(options: SyntheticPerformanceFixtureOptions, iconStrip: Array[Byte]): Vector[GeneratedMenuButton] =
    var reservations = GeneratedMenuButtonReservations()
    (0 until options.menuCount).toVector.map { index =>
      val spec =
        GeneratedMenuButtonSpec(
          name = f"Synthetic Menu ${index + 1}%02d",
          description = "Synthetic benchmark submenu.",
          parentId = TopLevelMenuIds.Fire,
          itemOrder = index * 100,
          iconPng = iconStrip.toVector,
          seed = Some(s"synthetic-performance-menu-$index")
        )
      val button = GeneratedMenuButton.allocate(spec, reservations)
      reservations = GeneratedMenuButtonReservations(
        buttonIds = reservations.buttonIds + button.id,
        tgis = reservations.tgis ++ GeneratedMenuButton.generatedTgis(button.id)
      )
      button
    }

  private def writeButtonPackage(plugins: Path, buttons: Vector[GeneratedMenuButton]): Either[String, Unit] =
    val path = plugins.resolve("000-synthetic").resolve("synthetic-submenus.dat")
    DbpfPackageWriter.write(path, buttons.flatMap(_.writableEntries)).map(_ => ())

  private def writeBuildingPackages(
      plugins: Path,
      options: SyntheticPerformanceFixtureOptions,
      buttons: Vector[GeneratedMenuButton],
      iconStrip: Array[Byte]
  ): Either[String, Unit] =
    val writes =
      (0 until options.packageCount).toVector.map { packageIndex =>
        val packageFolder = plugins.resolve(f"410-synthetic/synthetic-package-$packageIndex%04d")
        val path = packageFolder.resolve(f"synthetic-buildings-$packageIndex%04d.dat")
        val entries =
          (0 until options.entriesPerPackage).toVector.flatMap { entryIndex =>
            buildingEntries(packageIndex, entryIndex, options.entriesPerPackage, buttons, iconStrip)
          }
        DbpfPackageWriter.write(path, entries)
      }
    firstError(writes) match
      case Some(message) => Left(message)
      case None          => Right(())

  private def buildingEntries(
      packageIndex: Int,
      entryIndex: Int,
      entriesPerPackage: Int,
      buttons: Vector[GeneratedMenuButton],
      iconStrip: Array[Byte]
  ): Vector[DbpfWritableEntry] =
    val globalIndex = packageIndex * entriesPerPackage + entryIndex
    val iid = BuildingInstanceBase + globalIndex
    val group = BuildingGroupBase + packageIndex
    buildingEntries(
      SyntheticBuildingSpec(
        targetTgi = TgiKey(TgiKey.ExemplarType, group, iid),
        name = f"Synthetic Building $globalIndex%05d",
        nameTgi = TgiKey(TgiKey.LTextType, NameGroup, iid),
        descriptionTgi = TgiKey(TgiKey.LTextType, DescriptionGroup, iid),
        iconTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, iid),
        parentButton = buttons(globalIndex % buttons.size),
        itemOrder = globalIndex * 10,
        plopCost = 1000 + (globalIndex % 128),
        lotResourceKey = iid
      ),
      iconStrip
    )

  private def buildingEntries(spec: SyntheticBuildingSpec, iconStrip: Array[Byte]): Vector[DbpfWritableEntry] =
    Vector(
      DbpfWritableEntry.Exemplar(
        DbpfExemplarResource(
          entryTgi = spec.targetTgi,
          parent = spec.parent,
          isCohort = false,
          properties =
            if spec.propertiesFromParent then Vector(DbpfWritableProperty.StringSingle(Sc4SubmenuProperties.ExemplarName, spec.name))
            else buildingProperties(spec)
        )
      ),
      DbpfWritableEntry.LText(DbpfLTextResource(spec.nameTgi, spec.name)),
      DbpfWritableEntry.LText(DbpfLTextResource(spec.descriptionTgi, s"${spec.name} generated for SC4 Menu Builder performance checks.")),
      DbpfWritableEntry.Png(DbpfPngResource(spec.iconTgi, iconStrip))
    )

  private def buildingProperties(spec: SyntheticBuildingSpec): Vector[DbpfWritableProperty] =
    Vector(
      DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ExemplarType, ExemplarTypes.Building),
      DbpfWritableProperty.StringSingle(Sc4SubmenuProperties.ExemplarName, spec.name),
      DbpfWritableProperty.U32Multi(Sc4SubmenuProperties.BuildingSubmenus, Vector(spec.parentButton.id)),
      DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemOrder, spec.itemOrder),
      DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemIcon, spec.iconTgi.iid),
      DbpfWritableProperty.U32Single(Sc4SubmenuProperties.LotResourceKey, spec.lotResourceKey),
      DbpfWritableProperty.U32Multi(Sc4SubmenuProperties.UserVisibleNameKey, Vector(spec.nameTgi.tid, spec.nameTgi.gid, spec.nameTgi.iid)),
      DbpfWritableProperty.U32Multi(Sc4SubmenuProperties.ItemDescriptionKey, Vector(spec.descriptionTgi.tid, spec.descriptionTgi.gid, spec.descriptionTgi.iid)),
      DbpfWritableProperty.U32Single(Sc4SubmenuProperties.PlopCost, spec.plopCost),
      DbpfWritableProperty.U32Multi(Sc4SubmenuProperties.OccupantGroups, Vector(OccupantGroupIds.Landmark, OccupantGroupIds.CsLow))
    )

  private def writeMessyPackages(
      plugins: Path,
      options: SyntheticPerformanceFixtureOptions,
      buttons: Vector[GeneratedMenuButton],
      iconStrip: Array[Byte]
  ): MessyWrites =
    if !options.includeMessyCases then MessyWrites.empty
    else
      val writes = Vector.newBuilder[Either[String, ?]]
      writes += writeOverridePackage(plugins, options, buttons, iconStrip)
      writes += writeDisabledPackage(plugins, buttons, iconStrip)
      writes += writeCorruptPackage(plugins)
      writes += writeInheritedPackage(plugins, buttons, iconStrip)
      writes += writeSplitResourcePackages(plugins, buttons, iconStrip)
      writes += writeNotInstalledPatchPackage(plugins, buttons)
      MessyWrites(
        writeResults = writes.result(),
        pluginPackages = 7,
        buildingEntries = 4,
        overrideEntries = 1,
        inheritedEntries = 1,
        splitResourceEntries = 1,
        disabledPackages = 1,
        corruptPackages = 1,
        notInstalledPatchTargets = 1
      )

  private def writeOverridePackage(
      plugins: Path,
      options: SyntheticPerformanceFixtureOptions,
      buttons: Vector[GeneratedMenuButton],
      iconStrip: Array[Byte]
  ): Either[String, Unit] =
    val path = plugins.resolve("990-synthetic-messy/overrides/synthetic-overrides.dat")
    val targetIid = BuildingInstanceBase
    val entries =
      buildingEntries(
        SyntheticBuildingSpec(
          targetTgi = TgiKey(TgiKey.ExemplarType, BuildingGroupBase, targetIid),
          name = "Synthetic Building Override",
          nameTgi = TgiKey(TgiKey.LTextType, NameGroup, MessyInstanceBase),
          descriptionTgi = TgiKey(TgiKey.LTextType, DescriptionGroup, MessyInstanceBase),
          iconTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, MessyInstanceBase),
          parentButton = buttons((options.packageCount * options.entriesPerPackage) % buttons.size),
          itemOrder = -500,
          plopCost = 7777,
          lotResourceKey = targetIid
        ),
        iconStrip
      )
    DbpfPackageWriter.write(path, entries).map(_ => ())

  private def writeDisabledPackage(
      plugins: Path,
      buttons: Vector[GeneratedMenuButton],
      iconStrip: Array[Byte]
  ): Either[String, Unit] =
    val path = plugins.resolve("990-synthetic-messy/disabled/synthetic-disabled.dat.disabled")
    val iid = MessyInstanceBase + 1
    val entries =
      buildingEntries(
        SyntheticBuildingSpec(
          targetTgi = TgiKey(TgiKey.ExemplarType, MessyGroupBase, iid),
          name = "Synthetic Disabled Building",
          nameTgi = TgiKey(TgiKey.LTextType, NameGroup, iid),
          descriptionTgi = TgiKey(TgiKey.LTextType, DescriptionGroup, iid),
          iconTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, iid),
          parentButton = buttons.head,
          itemOrder = -400,
          plopCost = 3000,
          lotResourceKey = iid
        ),
        iconStrip
      )
    DbpfPackageWriter.write(path, entries).map(_ => ())

  private def writeCorruptPackage(plugins: Path): Either[String, Unit] =
    val path = plugins.resolve("990-synthetic-messy/corrupt/synthetic-corrupt.dat")
    try
      Files.createDirectories(path.getParent)
      Files.write(path, "not a DBPF package".getBytes(StandardCharsets.UTF_8))
      Right(())
    catch case NonFatal(error) =>
      Left(s"Could not write synthetic corrupt package: ${Option(error.getMessage).getOrElse(error.getClass.getSimpleName)}")

  private def writeInheritedPackage(
      plugins: Path,
      buttons: Vector[GeneratedMenuButton],
      iconStrip: Array[Byte]
  ): Either[String, Unit] =
    val path = plugins.resolve("990-synthetic-messy/inherited/synthetic-inherited.dat")
    val iid = MessyInstanceBase + 2
    val cohortTgi = TgiKey(TgiKey.CohortType, MessyGroupBase, iid)
    val spec =
      SyntheticBuildingSpec(
        targetTgi = TgiKey(TgiKey.ExemplarType, MessyGroupBase, iid),
        name = "Synthetic Inherited Building",
        nameTgi = TgiKey(TgiKey.LTextType, NameGroup, iid),
        descriptionTgi = TgiKey(TgiKey.LTextType, DescriptionGroup, iid),
        iconTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, iid),
        parentButton = buttons(1 % buttons.size),
        itemOrder = -300,
        plopCost = 4000,
        lotResourceKey = iid,
        parent = cohortTgi,
        propertiesFromParent = true
      )
    val cohort =
      DbpfWritableEntry.Exemplar(
        DbpfExemplarResource(
          entryTgi = cohortTgi,
          parent = TgiKey(0, 0, 0),
          isCohort = true,
          properties = buildingProperties(spec.copy(parent = TgiKey(0, 0, 0), propertiesFromParent = false))
        )
      )
    DbpfPackageWriter.write(path, cohort +: buildingEntries(spec, iconStrip)).map(_ => ())

  private def writeSplitResourcePackages(
      plugins: Path,
      buttons: Vector[GeneratedMenuButton],
      iconStrip: Array[Byte]
  ): Either[String, Unit] =
    val iid = MessyInstanceBase + 3
    val spec =
      SyntheticBuildingSpec(
        targetTgi = TgiKey(TgiKey.ExemplarType, MessyGroupBase, iid),
        name = "Synthetic Split Resource Building",
        nameTgi = TgiKey(TgiKey.LTextType, NameGroup, iid),
        descriptionTgi = TgiKey(TgiKey.LTextType, DescriptionGroup, iid),
        iconTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, iid),
        parentButton = buttons(2 % buttons.size),
        itemOrder = -200,
        plopCost = 5000,
        lotResourceKey = iid
      )
    val allEntries = buildingEntries(spec, iconStrip)
    val exemplarPath = plugins.resolve("991-synthetic-split/synthetic-split-exemplar.dat")
    val resourcePath = plugins.resolve("991-synthetic-split/synthetic-split-resources.dat")
    for
      _ <- DbpfPackageWriter.write(exemplarPath, allEntries.collect { case entry @ DbpfWritableEntry.Exemplar(_) => entry }).map(_ => ())
      _ <- DbpfPackageWriter.write(
        resourcePath,
        allEntries.collect {
          case entry @ DbpfWritableEntry.LText(_) => entry
          case entry @ DbpfWritableEntry.Png(_)   => entry
        }
      ).map(_ => ())
    yield ()

  private def writeNotInstalledPatchPackage(plugins: Path, buttons: Vector[GeneratedMenuButton]): Either[String, Unit] =
    val path = plugins.resolve("990-synthetic-messy/patches/synthetic-not-installed-patch.dat")
    val patch =
      DbpfCohortPatch(
        entryTgi = TgiKey(TgiKey.CohortType, GeneratedPatchIds.ExemplarPatchGroupId, MessyPatchInstance),
        targetPairs = Vector(MessyGroupBase -> (MessyInstanceBase + 0x7fff)),
        properties = Vector(DbpfWritableProperty.U32Multi(Sc4SubmenuProperties.BuildingSubmenus, Vector(buttons.head.id)))
      )
    DbpfPackageWriter.write(path, Vector(DbpfWritableEntry.CohortPatch(patch))).map(_ => ())

  private def firstError(results: Vector[Either[String, ?]]): Option[String] =
    results.collectFirst { case Left(message) => message }

  private def iconStripPng(): Array[Byte] =
    val width = 176
    val height = 44
    val image = BufferedImage(width, height, BufferedImage.TYPE_INT_ARGB)
    val graphics = image.createGraphics()
    try
      graphics.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON)
      val colors = Vector(
        Color(0x7a7a7a),
        Color(0x3fcf74),
        Color(0xf2f2f2),
        Color(0xffffff)
      )
      colors.zipWithIndex.foreach { case (color, frame) =>
        val x = frame * 44
        graphics.setColor(color)
        graphics.fillRoundRect(x + 2, 2, 40, 40, 8, 8)
        graphics.setColor(new Color(0x152033))
        graphics.fillOval(x + 12, 12, 20, 20)
        graphics.setColor(new Color(0xb68cff))
        graphics.drawLine(x + 10, 32, x + 34, 8)
      }
    finally graphics.dispose()
    val output = ByteArrayOutputStream()
    try
      ImageIO.write(image, "png", output)
      output.toByteArray
    finally output.close()
