package ch.jevans.sc4menu.menu

class CoreMenuIconCatalogSuite extends munit.FunSuite:
  test("game artwork is absent from the application classpath") {
    val descriptors = CoreMenuIconCatalog.ParentIconDescriptors ++ CoreMenuIconCatalog.GroupIconDescriptors
    descriptors.foreach { case (_, descriptor) =>
      assertEquals(getClass.getResource(s"/ch/jevans/sc4menu/core-icons/${descriptor.relativePath}"), null)
    }
  }
