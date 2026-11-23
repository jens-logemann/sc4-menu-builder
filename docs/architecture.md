# Architecture

SC4 Menu Builder is a Java/Scala Swing application. Domain analysis derives a read-only view of DBPF inputs; durable managed intent drives generated output. Runtime menu images are resolved from configured game data and cached locally.

## Source areas

| Area | Responsibility |
| --- | --- |
| `config` | Configuration, validation and runtime paths through `AppPaths`. |
| `scan`, `dbpf`, `model` | File discovery, resource parsing, TGI identity and override/load-order facts. |
| `menu` | Placement, cohort inheritance, catalog order, draft operations and generated Exemplar Patch planning/writing. |
| `managed` | Durable project intent, operation identity, codec/repository IO, Session authority and output health. |
| `resource` | Typed LTEXT/PNG resource ownership, edits and bindings. |
| `cache`, `workspace` | Source-aware indexes, reusable metadata, snapshot construction and analysis inputs. |
| `ui` | Swing composition, typed input capture, worker admission, current-result adoption and presentation. |
| `fork/scdbpf`, `project` | Reproducible pinned source overlay and build/test isolation. |
| `tools` | Bootstrap, synthetic performance, recovery and release verification. |

Application packages use `ch.jevans.sc4menu`. Build and dependency versions are pinned in [application metadata](../src/main/resources/ch/jevans/sc4menu/app.properties).

## State and output

`MenuBuilderSnapshot` is the scanned base. `MenuEditDraft` is the current editing view. `ManagedMenuProject` is durable intent; generated DAT files are rebuildable artifacts. Preview and Health must use the same managed replacement semantics as Write.

Settings and cached state are resolved through `AppPaths`, independently of the shell's working directory. A JVM `sc4.menu.builder.home` override takes precedence over `SC4_MENU_BUILDER_HOME`. Never derive additional settings/cache/log paths directly from the working directory.

Generated placement uses cohort-based Exemplar Patch resources. Original Plugins, core game data and canonical sources remain analysis inputs. Guarded generated-output operations and project migration have explicit destination and currentness capabilities. See [managed edit/export invariants](managed-edit-export-invariants.md).

## UI ownership map

| Responsibility | Owners |
| --- | --- |
| Snapshot load, reload admission and accepted publication | `WorkspaceReloadAdmission`, `WorkspaceSnapshotPublication`, snapshot generation/reset/render owners. |
| Tree models and view restoration | `TreeBrowsingController`, `TreeModelBuildController`. |
| Entry rows and view restoration | `EntryBrowsingController`, row build/cache/projection owners. |
| Foreground analysis admission and rendering | `ForegroundEntryAnalysisCoordinator`, `ForegroundEntryAnalysisController`, `TargetAnalysisSession`. |
| Background display coverage and adoption | `BackgroundEntryAnalysisCoordinator`, `PluginAnalysisPrewarmController`. |
| Row snapshot prewarming | `EntryRowSnapshotPrewarmCoordinator`, `EntryRowSnapshotPrewarmController`. |
| Global icon-source readiness | `GlobalEntryIconSources`; per-scope visible owner sets remain window facts. |
| Tree-summary cache readiness, draft deltas and retry | `TreeEntrySummaryCoordinator`, `TreeFilterSummaryController`, `TreeEntrySummaryCacheSupport`. |
| Draft history and refresh effects | `DraftChangeController`, `EntryDraftState`, `MainWindowRefreshController`, `EntryAnalysisInvalidationController`. |
| Managed button, location and alias commands | Focused command owners and captured `ManagedProjectSession` requests. |
| Export and Health | `ExportWriteController`, preview/Health owners and captured persistence capabilities. |
| Window preferences and presentation | `WindowPreferencesController`, `MainWindowChrome`, preferences reset and divider owners. |

`MainApp` composes these owners and retains window facts, view construction, localized adapters, domain-input capture and ordered cross-owner reset effects. A coordinator composes existing mechanisms; it does not add another executor or copy the same mutable state into a service.

## Threads and authority

Swing mutations and admission occur on the EDT. Expensive data work and persistence run in existing worker/IO owners. Captured inputs include the relevant snapshot, scope, draft, output preparation and Session capability.

A completed write can remain valid on disk after the UI context has changed. Adoption checks must reject stale results without pretending that committed bytes were rolled back. Running persistence retains its physical lease until exit; queued work can be abandoned before it starts. Busy indicators belong to captured operations so old completions cannot finish newer work.

Foreground entry analysis uses scope, display mode and candidate coverage rather than a global generation veto. Partial/candidate results remain transient and do not certify complete shared caches. Tree summaries prefer installed row facts before a coverage-qualified cached plugin lookup; unavailable coverage triggers later preparation rather than a foreground cache upgrade.

## Data access and caches

Reuse directory/exemplar metadata and packed display snapshots before opening DBPF resources again. Cache identity includes source and draft context as appropriate; corrupt or incomplete inputs must not certify full-coverage persisted results.

Cache hits must preserve their cheap path. Targeted lookup should read only required resources. Row/tree projections reuse prepared base data; shared derived display results retain identity during stable cache lookups. Source completeness and UI publication currentness are separate checks.

See [performance methodology](performance.md), [testing](testing.md), and the source-overlay [upstream guide](../fork/scdbpf/UPSTREAM.md) for reproducible verification.

## Limits to preserve in reviews

Writer/migration admission is process-local. It does not coordinate unrelated processes or freeze source bytes against external edits. Path checks are observations; aliasing, unobserved root replacement and changes outside the application require conservative validation and explicit diagnosis. A set of filesystem operations is not a global crash-atomic transaction. Preserve incomplete recovery information and committed-output facts rather than claiming rollback that did not occur.
