package ch.jevans.sc4menu

class AppInfoSuite extends munit.FunSuite:
  test("loads shared application metadata") {
    assertEquals(AppInfo.name, "SC4 Menu Builder")
    assertEquals(AppInfo.version, "0.1.0-alpha.1")
    assertEquals(AppInfo.scalaVersion, "3.8.2")
  }

  test("exposes direct dependencies with useful versions and links") {
    val dependencies = AppInfo.directDependencies.map(item => item.name -> item).toMap

    assertEquals(dependencies("scdbpf").version, Some("0.3.0"))
    assert(dependencies("scdbpf").url.contains("github.com/memo33/scdbpf"))
    assertEquals(dependencies("FlatLaf").version, Some("3.6.2"))
    assertEquals(dependencies("sbt").version, Some("1.12.11"))
  }

  test("exposes SC4 references used by the About dialog") {
    val references = AppInfo.sc4References.map(item => item.name -> item).toMap

    assert(references("memo33 Submenus DLL").url.contains("github.com/memo33/submenus-dll"))
    assert(references("Scoty Submenus & Icons Collection").url.contains("community.simtropolis.com/files/file/36825-scoty-submenus-icons-collection/"))
    assertEquals(references("Scoty Submenus & Icons Collection").note, "Canonical submenu tree and menu-button icon source.")
  }
end AppInfoSuite
