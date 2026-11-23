# Plugin indexing and cache strategy

Caches accelerate analysis of large Plugins collections without modifying original game/plugin/canonical files. All persistent cache state is under `AppPaths.cacheDirectory`; parsing, reconstruction and large IO stay off the EDT. See [architecture](architecture.md) for worker/state owners and [performance](performance.md) for reproducible checks.

## Source identity and startup

`PluginManifestCache` stores profile-keyed manifests using normalized Plugins root and disabled-file mode. Records include relative path, kind/state, size, mtime and directory facts. Startup can display a matching cached file list while background validation checks current inputs. Changed inputs require accepted Refresh before writing; validation does not silently replace the user's editing context.

Manual Refresh and generated-output refresh use filesystem-backed discovery. Directory-only metadata drift can refresh the manifest after a full scan proves the file list unchanged, avoiding repeated unnecessary validation work.

Metadata freshness cannot detect an in-place rewrite that preserves size and mtime. Hashing every package at every startup would defeat the warm path; use explicit Rebuild Caches and Refresh to recover from such changes. Future content probes need selective scope and benchmark evidence.

## Cache layers

| Layer | Owners and reusable facts |
| --- | --- |
| File discovery | `PluginManifestCache`: profile identity, file/directory metadata and validation inputs. |
| Package directories | `PluginDirectoryCache`: TGI/resource-kind entries for global indexing. |
| Exemplar metadata | `PluginExemplarMetadataCache`: menu-relevant properties and cohort facts; `PluginPackageMetadataCacheRefresh` combines directory/exemplar refresh where possible. |
| Core data | Separate core directory/exemplar caches for game inputs. |
| Derived analysis | Metadata bundle, startup graph and plugin-vanilla graph caches; lazy TGI/display sidecars avoid broad hydration for a selected scope. |
| Tree/button resources | Canonical tree and button resource caches; extracted core-menu icon cache. |
| Display resources | Entry display resource and compact name caches, with separate names versus image coverage. |
| Entry rows/search | `EntryRowSearchStore` persists stable search facts and eligible complete row snapshots. |
| Tree summaries | `TreeEntrySummaryCacheSupport` and tree-summary cache reuse counts/classification without foreground full analysis. |

Packed directory/exemplar shards reduce small-file overhead. A combined package read reuses directory candidate facts rather than reopening the same DBPF for each stage. Warm paths reuse prepared metadata and targeted resource lookup; explicit full materialization is reserved for a caller that needs the full result.

All TGI occurrences and override chains remain available; an effective winner does not erase provenance. Relevant exemplar properties retain cohort inheritance and raw inspection data. Corrupt packages produce diagnostics and retryable misses rather than aborting the whole index.

## Invalidation and scope

Binary layouts have wire versions. `CacheSemanticVersions` describes interpretation changes and transitive dependencies; bump the relevant semantic token when placement/display/search meaning changes, and the wire version when encoding changes. Maintenance also accounts for obsolete formats.

Source-sensitive caches use source metadata identity. Draft-sensitive projections include managed operations/resources/output context as appropriate. Location-review labels are reapplied by current projection; stable row-search facts must not absorb volatile draft, review, output or relationship terms.

Cached search candidates are advisory. Current projection reapplies search/filters and includes volatile edited targets so persisted facts cannot hide unsaved work. Selected-menu and candidate results may read complete persisted facts but may not overwrite them.

Stable session lookups preserve existing derived identity. Do not rebuild merged maps on every read or create a second index with slightly different placement/display rules.

## Completeness and persistence

`TargetAnalysisResult.canPersistFullEntryRows` requires unscoped, finished, source-complete full coverage with names. Partial/candidate or interrupted results cannot certify a complete row cache. Name coverage is separate from icon-image hydration; names-only prewarm must not silently open image payloads.

`DbpfReadCompleteness` distinguishes DBPF read failures from ordinary domain warnings. Incomplete sources withhold full-coverage projections while healthy package metadata remains reusable and failed packages retry. Resource caches can retain unambiguous valid positives or genuine absence without certifying warning-bearing coverage.

Persistence fences retire work after clear/rebuild. Captured producer/save ownership controls queued work and final replacement; encoding stays outside short replacement critical sections. Physical saved bytes and permission for current UI adoption remain separate facts.

Graph publication uses unique stages and a main-file commit marker for matching sidecars. Cooperating lazy readers settle before replacement/clear removes their backing files. This is process-local recovery, not multi-file rollback or crash durability across every filesystem operation.

## Core-menu artwork

Parent/group artwork is extracted from configured core DATs during background startup and cached locally. The application starts with generic presentation until accepted icons arrive. Fingerprints include configured source metadata and requested TGIs. Missing or diagnostic-bearing inputs and empty/failed resolutions are not persisted as complete icon results; extraction remains usable after a cache-save failure, with a diagnostic. No game artwork or cache bytes belong in the repository or release payload.

## Recovery and verification

A stale, corrupt or incompatible cache is a miss. Do not assume every reader deletes rejected bytes: manifest, row and summary readers preserve them for recovery; successful saves can heal them and explicit maintenance owns removal.

Rebuild Caches preserves the current snapshot, draft, undo and autosave state. Accepted Refresh is required before subsequent writes. Cache mutation guards and source fingerprints protect cooperating operations; they do not coordinate unrelated application processes or freeze external source files. Separate processes should use separate application homes.

Use synthetic mixed and healthy cold/warm [performance profiles](performance.md) to check source reads, lazy cache reuse, completeness and budgets. Owner/reader/writer contracts separately check interleaving, failure, maintenance and stale publication. Compare equivalent inputs/cache states; summed parallel task spans are not wall time. Native desktop and in-game validation remain separate.
