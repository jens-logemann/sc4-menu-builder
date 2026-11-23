package ch.jevans.sc4menu

import java.util.Properties
import scala.util.Properties as ScalaProperties
import scala.util.Using

object AppInfo:
  private val ResourcePath = "/ch/jevans/sc4menu/app.properties"

  final case class LinkedItem(name: String, version: Option[String], url: String, note: String)

  lazy val name: String =
    metadataValue("app.name", "SC4 Menu Builder")

  lazy val version: String =
    metadataValue("app.version", "0.1.0-alpha.1")

  lazy val description: String =
    metadataValue("app.description", "Non-destructive SimCity 4 menu editor.")

  lazy val scalaVersion: String =
    metadataValue("scala.version", ScalaProperties.versionNumberString)

  lazy val sbtVersion: String =
    metadataValue("sbt.version", "unknown")

  lazy val directDependencies: Vector[LinkedItem] =
    Vector(
      LinkedItem("Java Runtime", Some(javaRuntimeVersion), "https://openjdk.org/", "Desktop runtime."),
      LinkedItem("Scala", Some(scalaVersion), "https://www.scala-lang.org/", "Application language."),
      LinkedItem("Java Swing", None, "https://docs.oracle.com/en/java/javase/25/docs/api/java.desktop/javax/swing/package-summary.html", "Desktop UI toolkit."),
      LinkedItem("FlatLaf", Some(metadataValue("flatlaf.version", "unknown")), "https://www.formdev.com/flatlaf/", "Modern Swing look and feel."),
      LinkedItem("scdbpf", Some(metadataValue("scdbpf.version", "unknown")), "https://github.com/memo33/scdbpf", "SimCity 4 DBPF parsing."),
      LinkedItem("jsquish", Some(metadataValue("jsquish.version", "unknown")), "https://central.sonatype.com/artifact/io.github.memo33/jsquish", "DXT texture decoding support."),
      LinkedItem("parboiled Scala", Some(metadataValue("parboiled.version", "unknown")), "https://github.com/sirthias/parboiled", "Parsing helper used by SC4 data tooling."),
      LinkedItem("sbt", Some(sbtVersion), "https://www.scala-sbt.org/", "Build tool."),
      LinkedItem("MUnit", Some(metadataValue("munit.version", "unknown")), "https://scalameta.org/munit/", "Unit test framework.")
    )

  lazy val sc4References: Vector[LinkedItem] =
    Vector(
      LinkedItem("memo33 Submenus DLL", None, "https://github.com/memo33/submenus-dll", "Submenu behavior and patch documentation."),
      LinkedItem("SC4 Resource Loading Hooks", None, "https://github.com/0xC0000054/sc4-resource-loading-hooks", "Runtime Exemplar Patch support."),
      LinkedItem("Scoty Submenus & Icons Collection", None, "https://community.simtropolis.com/files/file/36825-scoty-submenus-icons-collection/", "Canonical submenu tree and menu-button icon source."),
      LinkedItem("sc4pac GUI", None, "https://github.com/memo33/sc4pac-gui", "Visual design reference for this UI.")
    )

  lazy val javaRuntimeVersion: String =
    System.getProperty("java.runtime.version", System.getProperty("java.version", "unknown"))

  lazy val javaVmName: String =
    System.getProperty("java.vm.name", "unknown")

  lazy val osDescription: String =
    Vector(
      System.getProperty("os.name", "unknown"),
      System.getProperty("os.version", ""),
      System.getProperty("os.arch", "")
    ).filter(_.trim.nonEmpty).mkString(" ")

  private lazy val metadata: Properties =
    val properties = new Properties()
    Option(getClass.getResourceAsStream(ResourcePath)).foreach { stream =>
      Using.resource(stream)(properties.load)
    }
    properties

  private def metadataValue(key: String, fallback: String): String =
    Option(metadata.getProperty(key)).map(_.trim).filter(_.nonEmpty).getOrElse(fallback)
end AppInfo
