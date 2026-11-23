# Icon Composition

Source contract reviewed: 2026-10-09.

This guide describes implemented entry/button icon composition, configured source providers and remaining limits.

## Confirmed SC4 Icon Shape

- SC4 lot/menu icons are PNG resources with type `0x856DDBAC` and the canonical lot-icon group `0x6A386D26`.
- `Item Icon` stores the icon instance ID. The resolver should prefer `0x856DDBAC-0x6A386D26-<Item Icon>`.
- The in-game icon resource is a `176x44` strip containing four `44x44` frames.
- Project terminology for the four entry icon frames is: disabled, normal, selected, and highlighted.
- Canonical lot/submenu strip previews crop the normal frame. Observed default entry icons have no border. Special main-menu group art has a separate frame mapping described in [placement research](sc4-menu-placement-research.md).
- Button overlays are optional external inputs read from a configured source folder. No Scotty collection or mask art is bundled or granted by the project MIT license. Providers must supply canonical `176x44` PNG strips; decoding converts images to the composition representation.
- Public documentation found so far does not provide a canonical reusable non-button lot-icon mask. The SC4 Lot Icon Creator page confirms that icon tools commonly generate distinct normal/highlight frames with configurable frames, but it does not publish the mask/template.
- The available default masks are submenu-button masks, not proven lot-entry state masks. Do not silently apply them to entry icons as "correct" until verified.
- Local reverse-engineering with `IconStripAnalysisCli` shows that real lot-entry strips are not one fixed universal mask:
  - Maxis/core `0x6A386D26` icons use a full-frame greyscale/dimmed disabled state, mostly border-only selected/highlighted differences, and green/yellow-ish rounded state frames.
  - Core PNG `0x856DDBAC-0x6A386D26-0x00001111` is a flat magenta icon-state template. This is the best current source for the Maxis lot-entry rounded shape and highlighted/active white-mask pixels because the content is uniform.
  - Observed installed Flora icons use the same four-state structure but a different vivid cyan/magenta frame style.
  - Therefore the correct product model is "state frame/mask presets" rather than one baked-in mask. The current generated-entry default follows core strip analysis plus user-confirmed runtime behavior: disabled is greyed out, normal has no border, selected uses the core-derived darker outer outline with a light inner stroke, highlighted uses the stronger white active border with inner/corner emphasis, and rounded-corner exterior pixels remain fully transparent so the game menu background shows through.

Sources:

- SC4D Encyclopaedia `PNG`: <https://www.wiki.sc4devotion.com/index.php?title=PNG>.
- SC4Evermore `SC4 Lot Icon Creator 1.0` feature list: <https://www.sc4evermore.com/index.php/downloads/download/29-modding-and-creation-tools/80-sc4-lot-icon-creator>.

## Shared Image Engine

`Sc4IconStrip` provides canonical dimension checks, image decoding/PNG encoding and frame extraction; callers enforce canonical strip dimensions. It crops and fits/fills/stretches source images into `44x44`; repeats frames; and alpha-composites full-strip overlays. Image math stays outside Swing dialogs.

## Entry Builder And Existing Sources

`EntryIconBuilderDialog` opens from the resource editor. It supports source images, crop margins, fit/fill/stretch and live strip preview, returning bytes through `DisplayResourceEdit.IconPng`.

The generated entry style has a greyscale disabled frame, borderless normal frame, darker outer/light inner selected outline and stronger white highlighted border. This follows derived core-strip analysis and observed runtime behavior; it does not embed a copied proprietary mask. Rounded exterior pixels are transparent with non-black hidden RGB to avoid dark compositing edges.

- The builder has `Use Existing Icon...`, a searchable source picker fed by the global current menu tree: core group icons, top-level menu icons, submenu button icons including generated-button overlays, current/cached entry rows, and the background-prewarmed all-entry display/icon source cache. The selected source uses its normal frame as the editable base image.
- The existing-icon picker has contextual filters for the selected menu, entries in the selected menu, menu icons, canonical source menu icons, all entry icons, same folder, and same DAT/package file. It uses precomputed source metadata/search text plus a list model that replaces rows in one step instead of clearing/readding thousands of items. Generated submenu-button creation preselects entries in the selected menu. Existing submenu-button edits use the button's own submenu ID as selected-menu context.
- `Same Folder` and `Same DAT` intentionally use the source exemplar/package path carried by the entry/button display model, not by a separately resolved physical PNG-resource occurrence. Deduped icon sources retain all observed source package paths so folder/DAT filters survive sources discovered through multiple contexts. `Same Folder` uses the immediate source folder and, for `.sc4pac` installs, the package folder as a source-container boundary so nested package layouts remain useful in the picker.
- Existing-icon filters are offered only when they have at least one useful source besides the edited entry or button itself. This prevents self-only filters such as a one-item `Same DAT` from cluttering the popup.
- `Canonical Source Icons` filters resolved menu-tree sources identified by configured canonical tree button IDs, with a legacy Scotty path fallback for older/source-specific data.
- Raw PNG import in the resource editor is for already-complete `176x44` SC4 strips only and is labelled as `Import Strip...`; ordinary image files should go through `Build Icon...`.

## Menu-Button Builder And Providers

`MenuButtonIconBuilderDialog` serves generated-button creation and existing-button resource editing. It repeats source artwork or an existing icon's normal frame across four states and optionally applies a button overlay. Entry editing uses the entry-state builder and does not apply button masks.

`ButtonOverlayAssetCatalog` reads the configured overlay source, with the canonical tree folder as fallback. The catalog also accepts a supplied folder of complete icons. The current provider layout uses `Scoty_SubMenus_Collection` for full strips and `Scoty_Submenus_Mask` for masks. These are provider folder names, not project assets. The button dialog consumes masks through an overlay selector; there is no dedicated searchable chooser for the catalog's full-icon records. Image files and the shared existing-icon picker supply artwork.

`IconBuilderPreferences` defaults missing settings to `Tab 01 Overlay` only when that mask exists, remembers accepted selections, and preserves explicit `No Overlay`.

## Design Rules

- Never edit source icon files in Plugins, core DATs, or the configured canonical/overlay source folder.
- Keep generated icon output in managed project/export state as PNG bytes.
- Keep image math out of Swing components; dialogs should call shared image primitives.
- Store final PNG output in the managed project. Editable crop/mask recipes are not implemented.
- Use `NativeFileChooser` for user-visible file open/save paths so the app gets system dialogs where AWT supports them, with a Swing fallback for unsupported/headless cases. Directory selection is native on macOS through AWT's directory mode and falls back elsewhere.
- `apple.awt.application.appearance=system` must be set before AWT/Swing initialization so macOS native dialogs and title bars can follow the user's system light/dark mode.

## Local Analysis Tool

`IconStripAnalysisCli` scans configured core/Plugins inputs, analyzes canonical strips and reports differences from the normal frame. Supported options are `--source=core|plugins|all`, `--subfolder=PATH` (Plugins selection), `--limit=N`, `--samples=N`, `--parallelism=N` and `--include-non-lot-groups`.

It writes images only when explicitly given `--write=DIRECTORY`: stable-state template PNGs and a sample contact sheet. Choose a disposable analysis directory outside source/game inputs; those extracted or derived files are local research output, not distributable project art. `--limit` limits analyzed strips after indexing, not the number of files scanned. No complete model-render selection or user-selectable entry-state preset system is implemented.
