# Internationalization

SC4 Menu Builder uses Java's standard `ResourceBundle` mechanism for user-facing interface text.

## Runtime Model

- Bundle base name: `ch.jevans.sc4menu.i18n.Messages`
- Runtime helper: `ch.jevans.sc4menu.i18n.I18n`
- Supported language catalog: `ch.jevans.sc4menu.i18n.UiLanguage`
- Persisted setting: `ui.languageTag` in the local settings file

The first-launch language follows the JVM default locale, normalized through `UiLanguage` (for example, `de-CH` maps to `de`). Settings exposes a Language combo box and applies the selected UI language when Settings is saved.

At startup, an existing standard `SimCityLocale.dat` selection is aligned with the saved UI language only when the matching DAT exists. In Settings, changing the language updates a blank locale field or a standard locale path recognized under either the current or initially configured game-data folder; the proposed path is subject to Settings validation. Explicit custom locale paths are preserved.

Migrated coverage includes main chrome, Settings and first-run warnings, Maintenance, About, search/filter bars, Entries headers, Export, Diagnostics and Health/details, edit and icon dialogs, popups, file-manager errors, and visible status/progress messages.

Tab selection preferences must not depend on localized labels. Main and Diagnostics tabs use stable IDs through `UiTabIds`; old localized or English tab labels are not migration inputs.

## Supported Game Languages

The language list is a bundled catalog of commonly supported SC4 languages. Mounted SimCity 4 installs may contain many or all language folders, so folder presence is treated as available locale data, not as user preference. `UiLanguage.discoverFromGameDataFolder` maps discovered folder names back to this catalog only so setup can choose the `SimCityLocale.dat` matching the current UI language, falling back to English or another available file if needed.

Current shipped language tags:

- `en` English
- `de` German
- `fr` French
- `it` Italian
- `es` Spanish
- `nl` Dutch
- `sv` Swedish
- `da` Danish
- `fi` Finnish
- `nb` Norwegian
- `pl` Polish
- `pt` Portuguese
- `ja` Japanese
- `ko` Korean
- `th` Thai
- `zh-Hans` Chinese (Simplified)
- `zh-Hant` Chinese (Traditional)

If a mounted SC4 install exposes a `SimCityLocale.dat` folder that is not represented here, update `UiLanguage.Supported`, add a matching bundle file, and extend `I18nSuite`.

## Adding Or Changing UI Strings

1. Add or update the key in `src/main/resources/ch/jevans/sc4menu/i18n/Messages.properties`.
2. Add or update the same key in every localized `Messages_*.properties` file.
3. Use `I18n.text("key")` or `I18n.text("key", arg1, arg2)` at the UI boundary.
4. Use `MessageFormat` placeholders (`{0}`, `{1}`) for dynamic values. Single quotes matter only for messages with arguments because `I18n` formats through `MessageFormat` only when arguments are supplied.
5. Keep technical identifiers such as TGI values out of translatable prose where possible; put them in arguments or detail sections.
6. For visible Swing tab labels, persist a stable ID instead of the label text.
7. Run `I18nSuite`. It fails when a localized bundle is missing a key from the English base bundle, has an extra stale key, loses placeholders, leaves ordinary user-facing UI text as exact English fallback, or leaves help/onboarding topics untranslated.

Do not add new hard-coded user-facing strings to already-migrated surfaces. If a feature needs several strings, migrate that feature as a coherent slice and update every localized bundle in the same change.

Help and onboarding topics (`help.topic.*`) are first-class UI text, not optional documentation. Add or update those title/body keys in every supported bundle in the same change as the English text, preserving HTML structure and external links.

Log-file entries, CLI/debug traces, profiler span names, and developer diagnostics do not need translation. Keep them stable English unless the same text is displayed directly to a normal user in the Swing UI; in that case, add a separate UI-facing resource key instead of reusing a log sentence.

Stable SC4 technical terms such as `Plugin`, `TGI`, `DBPF`, `Exemplar`, `Cohort`, `LTEXT`, `DAT`, `PNG`, and `SC4` may remain untranslated when translating them would reduce clarity for modders. Translate the explanatory sentence around them instead.

## Translation Guidance

The current translations are generated from the English base text. They should be treated as complete first-pass coverage, not as community-reviewed localization. Ordinary UI strings should not fall back to English in any supported language. Remaining exact English matches are limited by `I18nSuite` to formulas, stable technical terms, or words whose spelling is naturally identical in a target language.

Keep English keys stable, use concise UI language, and prefer terminology already used by SimCity 4 modding communities when known. When a translation is uncertain, keep the key present, use a best-effort localized translation, and add a short note to the relevant follow-up doc for community review. Do not use English fallback for ordinary UI text as a shortcut.

For new or changed strings:

- Translate repeated short labels first because they appear across tables, details, tooltips, and dialogs.
- Preserve `MessageFormat` placeholders exactly (`{0}`, `{1}`, ...).
- Keep stable SC4 technical terms readable: `Plugin`, `TGI`, `DBPF`, `Exemplar`, `Cohort`, `LTEXT`, `DAT`, `PNG`, and `SC4`.
- Do not translate log-file entries, CLI/profiler labels, or developer diagnostics unless the same sentence is surfaced directly to normal users in Swing UI.
