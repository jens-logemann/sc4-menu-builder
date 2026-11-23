package ch.jevans.sc4menu.cache

/** Test-only metadata probe; UI contracts cannot access the cache registry directly. */
private[sc4menu] object PluginManifestAdmissionTestProbe:
  def retainedProfiles: Int = PluginManifestCache.saveOrdering.retainedPathCount
