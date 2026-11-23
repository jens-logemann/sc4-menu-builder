package ch.jevans.sc4menu.model

object GeneratedPatchIds:
  // SC4 Resource Loading Hooks recognizes Exemplar Patch cohorts by this fixed group ID.
  val ExemplarPatchGroupId: Int = 0xb03697d1

  // Tool-owned LTEXT resources need a normal resource group; unlike Exemplar Patch cohorts,
  // this group is only referenced by generated exemplar properties.
  val GeneratedResourceGroupId: Int = 0x53434d42 // "SCMB"
