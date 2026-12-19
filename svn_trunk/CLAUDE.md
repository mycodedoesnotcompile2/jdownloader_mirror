# JDownloader Project Rules

## Version Control

**This project uses SVN (Subversion).**

## Comments

**All code comments must be written in English.** This applies to every comment (line comments, block comments, Javadoc), regardless of the language used in the conversation.

**Use multi-line block comments (`/* ... */` or Javadoc `/** ... */`), not `//` line comments.** This applies to both single- and multi-line comments.

## Java Compatibility

**All Java code in this project must be Java 1.8 compatible.**

Java 1.8 language features (diamond operator, try-with-resources, multi-catch, switch on Strings, lambdas, streams, binary literals, underscores in literals) are allowed. Do not use features or APIs introduced after Java 1.8 (e.g. `var`, `List.of(...)`, `String.isBlank()`, records, text blocks).

## Nested Loops

**In nested loops every loop gets a label, and every `break` / `continue` that targets a loop names that label.** The reader then sees which loop is left or continued without counting braces, and a loop or `switch` added later cannot silently change the target.

- Name the label after what the loop works on, with the suffix `Loop` (e.g. `batchLoop`, `itemLoop`).
- A `break` that only leaves a `switch` stays without a label.

## Enum Evaluation

**Always evaluate `enum` values with a `switch` statement, never with `if` / `else if` chains.**

A `switch` over an enum makes every possible constant explicit, lets the compiler warn about unhandled constants, and keeps the branches easy to extend. Always include a `default` branch; when an enum value already has a dedicated branch but should share the fallback behaviour (e.g. `AUTO`), fall through into `default` by placing its `case` label directly above it.

**Forbidden:**
```java
if (mode == SubfolderByPackage.ENABLED) {
    result = true;
} else if (mode == SubfolderByPackage.DISABLED) {
    result = false;
} else {
    result = computeAuto();
}
```

**Correct:**
```java
switch (mode) {
case ENABLED:
    result = true;
    break;
case DISABLED:
    result = false;
    break;
case AUTO:
default:
    result = computeAuto();
    break;
}
```


## API Field Access (Null / Type Checks)

When parsing API responses (JSON/map fields), do **not** add defensive null-checks or type-checks for fields that are expected to exist. Access them directly and let a missing/malformed required field fail loudly — it signals an API change or a bug, not a case to silently absorb.

Add a null-check or type-check **only** when:

- the field is documented as **optional** in the API docs, or
- the field is explicitly requested to be guarded.

**Forbidden** (unnecessary guard on a required field):
```java
Object id = entries.get("id");
if (id != null && id instanceof Number) {
    link.setProperty("id", ((Number) id).longValue());
}
```

**Correct** (required field — access directly):
```java
final long id = ((Number) entries.get("id")).longValue();
```

**Correct** (field documented as optional — guard it):
```java
final Object description = entries.get("description"); // optional per API docs
if (description != null) {
    link.setComment(description.toString());
}
```

## Shared Plugin State (Cross-Instance Variables)

**Scope:** this rule applies **only to plugin classes** — a class that *is* a plugin or *extends* a plugin class (`PluginForHost` / `PluginForDecrypt`, or a base that extends one, e.g. `XFileSharingProBasic`, `UseNet`). It does **not** apply to:

- core/framework classes in `jd.plugins.*` that are not plugins (e.g. `DownloadLink`, `LinkInfo`, `DownloadInterface`) — they are loaded by the normal class loader, so their `static` fields are already shared and stay `static final`;
- helper or UI classes that merely *reference* or *use* a plugin but neither are a plugin nor extend a plugin class (e.g. a `jd.plugins.components.*` `AbstractToolBarAction`) — the same applies, keep `static final`.

Plugins are loaded through JDownloader's `PluginClassLoader`. For a field to be shared across plugin instances it must be:

- **`static`** — the value lives on the class, not the instance, and
- **not `final`** — so the class loader can carry the value across plugin (re)loads, and
- a **container type** — a class that is itself only a holder whose shared content lives *inside* it: `Map` / `Set` / `List`, or an `Atomic*` wrapper (`AtomicReference` / `AtomicLong` / `AtomicInteger` / `AtomicBoolean`).

A `static final` container is **not** reliably shared across instances loaded by different class loaders, so shared caches, tokens and counters must drop `final`.

| Shared state | Declare as |
|---|---|
| `long` / `int` counter | `static AtomicLong` / `static AtomicInteger` |
| `boolean` flag | `static AtomicBoolean` |
| `String` / object slot | `static AtomicReference<T>` |
| cache / lookup table | `static Map<...>` / `static Set<...>` / `static List<...>` |

**Example** (from `RedditComCrawler`):
```java
private static AtomicReference<String> CACHED_LOID           = new AtomicReference<String>();
private static AtomicLong              CACHED_LOID_TIMESTAMP = new AtomicLong(-1);
```

This applies only to container classes that hold shared **state**. An immutable constant — even one whose type is a container, such as a fixed `Arrays.asList(...)` of config values, or a `Pattern` — stays `static final`: it is a per-class constant, not shared cross-instance state.

## Search History Popup (Suggestions)

Applies to every search field that shows a history/suggestion popup. Reference implementation: `SearchField` together with `SearchHistoryManager`.

### Opening direction

The direction is a **fixed design decision per search field**, derived from where that field is placed in the UI. It is **not** calculated at runtime (no screen/window position or free-space checks):

- Search field sits at the **bottom edge** of the window → always open **upward**, above the field. This is the case for the download and linkgrabber search fields, which are always at the very bottom of the JD window.
- Search field sits at the **top or in the middle** of the window → always open **downward**, below the field.

### Sorting

The **newest entry is always the one closest to the search field**, the oldest entry is the farthest away. The list order therefore flips with the direction:

| Direction | Order (top → bottom) |
|---|---|
| Upward | oldest … newest (newest directly above the field) |
| Downward | newest … oldest (newest directly below the field) |

- `SearchHistoryManager.listMatching` returns the entries newest first → use as is for downward, reverse for upward.
- The first arrow key press (UP or DOWN, regardless of which one) selects the entry closest to the field (the newest). Further presses move through the list; moving past either end clears the selection, so the user gets back to the typed text.
- Without a selection the popup is scrolled to the entries closest to the field (the newest); with a selection it is scrolled to the selected entry.
- Inline completion always uses the newest matching entry, independent of the direction.

### Deleting entries

- `DELETE` with a selected entry removes that history entry and does **not** delete text. Without a selected entry `DELETE` behaves like in any text field.
- Every row has a remove icon at its right end. It is only shown for the highlighted row, but its space is always reserved so the text does not jump. A click on the icon removes the entry, a click anywhere else on the row applies it.
- Entries are removed via `SearchHistoryManager.remove(...)` (shared, persistent history), then the popup is refreshed.
- After a removal the selection moves to a neighbor so several entries can be removed in a row. The neighbor is chosen by age, not by screen position: the next **newer** entry (towards the search field) if there is one, else the next **older** one, else the selection is cleared. In a downward popup the newer neighbor is therefore the one above, in an upward popup the one below.

## Veto Reasons Instead of boolean

A method that checks something and returns `true`/`false` can return a **veto reason enum** instead, so that the caller gets the exact reason in the negative case. Examples: `Plugin.ChallengeRefreshVeto`, `ChallengeSolver.ChallengeVetoReason`.

**When to use it:** only if there are several *different* reasons for the negative result **and** the caller needs to know or process them (e.g. show the reason to the user, react differently per reason, log it). If there is one reason, or the caller only needs yes/no, keep `boolean`. Do not use a veto enum by default.

**"No veto" is `NONE`, never `null`:**

- Every veto enum has a `NONE` constant as its **last** constant. It means "no veto, the check passed".
- Methods returning a veto enum never return `null`. Callers compare against `NONE`.

**Naming and structure:**

- Nest the enum in the class that owns the check (like `Plugin.ChallengeRefreshVeto`), named `<Subject>Veto` or `<Subject>VetoReason`.
- Implement `LabelInterface` only if the reason is shown to the user. `NONE` returns `null` as label.
- Document each constant (Javadoc) with when it is returned.

## Throw After a Method That Only Ever Throws

When a method's sole purpose is to throw (it never returns normally), any call to it must be followed by an explicit `throw` — even though that code is unreachable. This keeps the compiler's control-flow analysis happy (e.g. definite-assignment, missing-return-statement) and documents the intent at the call site.

Prefer a `WTFException` (`org.appwork.exceptions.WTFException`) for this unreachable line — it signals "this can never happen" more clearly than a generic `PluginException(LinkStatus.ERROR_PLUGIN_DEFECT)`.

**Example** (from `HighWayMeFolder3`):
```java
if (account == null) {
    errorAccountNeeded();
    /* Unreachable code */
    throw new WTFException();
}
```
where `errorAccountNeeded()` always throws (e.g. `AccountRequiredException`).

## Plugin Methods Without @Override

Some plugin methods are looked up by the framework via reflection and do **not** exist in `PluginForHost` / `PluginForDecrypt`. Never add `@Override` to them, it would not compile. Do not "fix" the missing annotation either.

- `getMaxChunks(DownloadLink link, Account account)` — no `@Override`. (`isResumeable(DownloadLink, Account)` on the other hand does have one.)

## Tables

Applies to every table created in the JDownloader project.

### Structure

- Always extend `jd.gui.swing.jdgui.BasicJDTable<T>` (which extends `ExtTable<T>`) together with an `ExtTableModel<T>` and one `ExtColumn<T>` per column. Never use a raw `JTable` / `DefaultTableModel`. Plain `ExtTable` is only for the AppWorkUtils project.
- Give every table model a unique table ID (e.g. `new FilterTableModel("PackagizerFilterTable")`). Column visibility, order, widths and sort state are persisted under this ID.
- Reference implementation: `PackagizerFilterTable`.

### Selection

- Use `ListSelectionModel.MULTIPLE_INTERVAL_SELECTION` (already the `BasicJDTable` default).
- Ctrl+A (select all) must work in every table where anything can be done with the rows: context menu actions that change data or delete rows, or an "enabled" column. `ExtTable` already handles the shortcut (`onShortcutSelectAll()`), so it works as long as the table is focusable (`setFocusable(true)`, clicking a row must give it the focus, see `SolverOrderTable`), uses multiple selection and nothing swallows the key stroke. Do not disable or override it without a reason.
- Selection must always be preserved across model updates (add / remove / refresh): selected objects stay selected as long as they remain in the model.

### Sorting and columns

- All columns are sortable by default (provide a comparator).
- Exception: interactive columns whose values change live or frequently (counters, countdowns, progress, speed) may be left unsortable.
- Columns are hideable, reorderable and their widths are persisted (default `ExtTable` behaviour, keep it enabled).
- Columns that only ever hold short values of a known maximum length (e.g. an "enabled" checkbox column) may use fixed minimum / maximum widths.

### Display size and scrolling

- Tables are often displayed completely, without any scrollbar. That is the right choice if the table always has a fixed number of rows or never contains "many" rows (rule of thumb: up to about 20).
- To do so, override `isDisplayFullsizeAlways()` in the table and return `true` (see `SolverOrderTable`), and always put the table into the scroll pane returned by `createScrollPane()` instead of `new JScrollPane(table)`. It disables both scrollbars and forwards mouse wheel events to the next scroll pane above, so the surrounding panel still scrolls while the mouse is over the table. For manual sizing use `getFullDisplayHeight()` (includes the extra pixels that prevent a clipped last row and a scrollbar).
- Tables that scroll themselves must also use `createScrollPane()`. Once such a table is at its top/bottom and the user keeps scrolling in that direction, the wheel events are forwarded to the surrounding panel.

### Context menu and actions

- Override `onContextMenu`. Typical entries, as far as they fit the table: New, Remove, Duplicate.
- If the table has an "enabled" column, the context menu must contain `ToggleEnabledSelectionAction` (see `SolverOrderTable`, `PremiumAccountTable`).
- `onShortcutDelete`: Delete removes the selection through the same `RemoveAction` as the context menu. Delete asks for confirmation, Shift+Delete (`direct == true`) removes without confirmation.
- `setSearchEnabled(true)` for new tables.
- `onDoubleClick` opens the edit dialog, but only if the object has an editor. Otherwise do not override it.

### Threading and updates

- All access to the table and its model happens in the EDT (wrap in `EDTRunner`). Background threads only collect data.
- Frequently changing values (progress, countdown, speed) are refreshed by a periodic repaint of the affected columns, not by rebuilding the model.

## Package Tables: Selection and Scroll Position on Filter Changes

Applies to the package tables (`PackageControllerTable`: download list, linkgrabber) whenever a user facing filter is switched: the search, the linkgrabber quick filters, the views of the download list, and every new filter of this kind. Reference implementation: `UnfilteredTableState` (one per table, `table.getUnfilteredState()`) together with `TableStateSnapshot`.

A filter change rebuilds the model. Without extra handling the table keeps its pixel scroll position, which is an arbitrary place in the new rows, and `guessSelectedRows` may select a row that has nothing to do with the previous selection. Two kinds of filters are handled differently:

- **Filters that may stay active for a long time** (linkgrabber quick filters incl. hiding the sidebar or a section, download list views): Never go back to an older state, the user does not expect a selection or scroll position from hours ago. On every switch by the user only the current state is taken over: `UnfilteredTableState.keepStateAcrossRebuild()` (called after the filter change, before `recreateModel`). Selected nodes stay selected; if the lead node was visible and has its own row afterwards, it is kept at the same height on screen (so switching a filter and back returns to the same scroll position, limited by the start / end of the table), else the lead node (else the topmost selected node) is scrolled into view if it is not visible. Do not remember a plain scrollbar pixel value instead: the rows above it differ between filters, and the window size may change. Without a selection the scroll position is kept: the top or bottom edge if the table was scrolled there, else the first visible node.
- **Search** (a short "look something up" action): `UnfilteredTableState.setFilterActive(source, active)`, called before `recreateModel`. When the search starts, a `TableStateSnapshot` is taken. When it ends, it is restored, unless the user changed the selection while searching: that drops the snapshot (abort condition, e.g. search, select, clear the search, move the selected links), then the current state is taken over like above. Scrolling does not drop it. Switching a quick filter or view while searching does not drop it either. Changing the search text while searching is no start or end.
- **User selection detection:** A `ListSelectionListener` on the table's selection model. Selection changes while the model replaces its data (`isTableStructureChanging()`, incl. reselection and `guessSelectedRows`) and while `UnfilteredTableState` applies a state itself are ignored; everything else counts as user selection. A selection made programmatically on behalf of the user *during* a rebuild (e.g. QuickViewSelection in `FilterTable`) must call `getUnfilteredState().onUserSelection()` itself.
- **Snapshot contents:** selection (from `getSelectionInfo(true, true)`), lead/anchor, distance of the lead row to the top of the viewport (if visible), first visible node plus pixel offset, top/bottom edge. Lead/anchor and scroll position are read from the table at snapshot time, never from a (possibly cached) `SelectionInfo`, and also when nothing is selected (`getSelectionInfo` then returns an `EmptySelectionInfo`). The snapshot holds the nodes with strong references until it is restored or dropped; nothing is persisted across restarts.
- **After the rebuild** (`PackageControllerTableModel.runAfterRebuild` / `TableStateSnapshot.runAfterRebuild`, registered *after* the filter change and before `recreateModel`; it only runs after a rebuild that started after the registration, so a rebuild already running with the old filters does not trigger it). Do not listen to `structureChangedFired` for this.
- **Actions that replace the selected nodes** (e.g. merge to package) should select the resulting node themselves via `runAfterRebuild` and scroll it into view. Otherwise `guessSelectedRows` selects a neighbour row. Reference: `AbstractMergeToPackageAction.selectMergedPackage`.
- **Collapsed packages:** A node hidden inside a collapsed package (but passing the filter) counts as present; its package is selected / scrolled to instead. Never change the expanded state of a package for this.
- **Row lookup:** `PackageControllerTableModel.getRowforObject` returns -1 for children of a collapsed package. For many nodes at once use a single index of the table data (see `TableStateSnapshot.RowLookup`) instead of calling `getRowforObject` per node.
- Known, intentionally not handled yet: the restore (up to about 1 s after the switch) may overwrite a selection the user made in the meantime.

## Search Suggestions (Autocomplete / History)

Applies to every new text field that offers suggestions based on previous input. Reference implementation: `SearchField` together with `SearchHistoryManager`.

### History storage

- The history data always lives in a subclass of `org.jdownloader.gui.packagehistorycontroller.HistoryManager<T>` (singleton, persisted via config). Do not build ad-hoc history lists inside the GUI component.
- `HistoryManager` already handles: newest first, case-insensitive duplicate removal, cut to `getMaxLength()`, asynchronous save and save on shutdown. Do not re-implement this.
- The maximum length comes from a config value (`getMaxLength()`): `0` = history disabled (nothing is stored or suggested), default `25`, maximum `250`.
- A term is added to the history on Enter, when a history entry is chosen and on **permanent** focus loss (`!FocusEvent.isTemporary()`, e.g. not when switching to another window). Never while typing. A pending inline completion that has not been accepted is removed before storing on focus loss. This matches the other histories, which store on focus loss as well (e.g. download destination and package name in `AbstractNodePropertiesPanel`).

### Suggestion behavior

- Matching is case-insensitive.
  - Inline completion uses **prefix** matching: it appends the rest of the newest matching entry, selected, like a browser address bar. It keeps the spelling the user typed, only runs while the caret is at the end of the text, and is skipped when deleting text (Backspace / Delete).
  - The suggestion popup uses **contains** matching, newest first. An entry equal to the current text is not listed. An empty field lists all entries.
- While an inline completion is pending, filtering uses only the typed part. Moving the caret or clicking accepts the completion.
- The popup is non-focusable so focus and key events stay in the text field, and shows at most 10 rows. Opening direction, order and deleting of entries: see "Search History Popup".

### Keyboard and mouse

| Input | Behavior |
|---|---|
| Up / Down | Opens the popup if closed and moves the selection (selection rules: see "Search History Popup" > "Sorting"). |
| Enter | Accepts a pending inline completion, or applies the selected entry, or adds the typed text to the history. |
| Delete | Removes the selected entry, see "Search History Popup" > "Deleting entries". |
| ESC | First press closes the popup / removes a pending inline completion. The next press clears the field. |
| Mouse | Click on an entry applies it. Hovering selects a row. The remove icon is described under "Deleting entries". |

## Search Fields: Clear Button

Every **search field** (a field that only filters or looks something up, and is allowed to be empty) shows a clear button (X icon, `IconKey.ICON_CLOSE`) at its right end. It is only visible while the field contains text, clicking it empties the field (the mouse cursor turns into a hand over it).

- `HistorySearchField` draws it for all its subclasses (including `SearchField` of the download list and linkgrabber), so there is only one implementation. Do not draw an own clear button in a subclass. It reserves the space via `getInsets()`, so do not add an extra right border for it. Its click is consumed (`MouseEvent.consume()`): other click handlers of the field (e.g. "click into the empty field opens the history") must check `e.isConsumed()`. `isClearButtonEnabled()` returning `false` is only for fields that must not have one.
- Do **not** add it to fields that must always hold a value, e.g. the download directory selection, package name or file name fields. An X there would let the user create an invalid state.

## Search Fields: Search Icon

Every **search field** (same definition as above) shows a small search icon at the left, in front of the text: `IconKey.ICON_SEARCH`, 16 px, painted with 60 % opacity (`AlphaComposite` 0.6), vertically centered. Reserve its space with an empty left border (about 20 px) so the text starts behind the icon. A click on the icon behaves like a click into the text field.

- References: the search field of the advanced settings (`AdvancedSettings`, icon at the left edge) and `SearchField` of the download list and linkgrabber (icon right of the separator line of the category button, `SEARCH_ICON_SPACE`).
- If the field has a button or label at its left end (like the category button of `SearchField`), the icon goes right of it, directly in front of the text.

## Time and Durations

- Write durations with the existing constants, not with manual multiplication: `TimeUnit.MINUTES.toMillis(5)` instead of `5 * 60 * 1000l`.
- For calculations with time (e.g. elapsed time, timeouts, wait periods) use `Time.systemIndependentCurrentJVMTimeMillis()` (`org.appwork.utils.Time`) instead of `System.currentTimeMillis()`. It is independent of changes of the system clock.
- This also applies to timestamps that are only compared with each other (e.g. "requested" vs. "processed" markers to decide whether something is newer, like `structureChangeRequested` / `repaintRequested` in `PackageControllerTableModel`).
- Use it right away in every line you write or touch, even if the surrounding existing code still uses `System.currentTimeMillis()`. Do not copy `System.currentTimeMillis()` from existing code. If you touch a timestamp that is compared with other timestamps, switch all of them in that comparison group to the same clock, never mix both clocks.
- `System.currentTimeMillis()` is only for real wall-clock timestamps (e.g. a date that is stored or displayed).

## File Names and Package Names in the GUI

File names and package names can be very long. To display them safely in the GUI, prefer the existing components `jd.controlling.downloadcontroller.FileNameField` and `jd.controlling.downloadcontroller.PackageNameField` over plain labels / text fields.

## Icons

JDownloader has a paid license for [icons8.com](https://icons8.com), so icons from there may be used in the project. The license summary is kept in `JDownloader/ressourcen/licenses/icons8.license` (plus `Icons8_Paid_License.pdf`).

- Put new icons into the default theme `standard`: `JDownloader/themes/themes/standard/org/jdownloader/images/` (subfolders like `exttable/` or `logo/` as needed). `standard` is the theme every `Theme` starts with.
- The file name is the value of the `IconKey` constant plus the extension, e.g. `IconKey.ICON_SEARCH = "search"` is `search.png`.
- Add a license file next to every icon taken from icons8: same file name plus `.license`, containing the license URL `https://icons8.com/paid-license-99/#/`. Reference: `beer.png` and `beer.png.license`.

## Context Menu Actions: Selection via Callback

Applies to every action of the package tables (download list, linkgrabber) that derives from `CustomizableTableContextAppAction` / `CustomizableSelectionAppAction`. Reference implementation: `UnskipSelectionAction`, `UnskipCaptchasPackageAction`.

- Do **not** override the (deprecated) `actionPerformed` and do **not** call the blocking `getSelection()` / `getSelectionInfo(...)` in it. Building a `SelectionInfo` of a big selection takes time and would block the EDT.
- Override `onActionPerformed(ActionEvent, SelectionType, SelectionInfo)` instead. The base class delivers the selection through a callback (`EDTSelectionInfoCallback`), so it is calculated off the EDT and the method is then called in the EDT with the ready `SelectionInfo`.
- The same holds for the enabled state and name: calculate them in `onRequestUpdateSelection(Object, SelectionType, SelectionInfo)`, never read the selection synchronously in `requestUpdate`.
- Whatever else can take long (e.g. searching the whole download list with `DownloadController.getChildrenByFilter`) does not run in these callbacks either: use the `TaskQueue` (`TaskQueue.getQueue().add(new QueueAction<Void, RuntimeException>() { ... })`, so it runs in order with the other changes of the download list) and not a thread of its own, and only touch the GUI back in the EDT. Reference: `UnskipLinksAction#enqueue`.

## Captcha Wizard: JAntiCaptcha Is Minor

Applies to the Captcha Wizard (`CaptchaWizardDialog` and its tables) and everything else that orders, prefers or suggests captcha solvers to the user (rankings, recommendations, solver tables, notes). It does **not** apply to the order in which solvers are started while a captcha is solved, see the last point.

- The JAntiCaptcha solver (`JacSolverService`, `SolverType.JD_LOCAL`) is of minor importance: it only solves a few simple image captchas. **Every other solver is more important than JAntiCaptcha.**
- It must still be shown and mentioned (pre-check warning, solver tables, notes). Do not remove it.
- Wherever solvers are preferred or suggested to the user ("solves most types" ranking, combinations), JAntiCaptcha comes after all other solvers, never before an equal alternative.
- **Exception, the automatic sort order of the solver order table** (`CaptchaWizardDialog#applySortOrder`): among the usable solvers JAntiCaptcha is always at the very top, and the manual solvers always come in the order dialog in JDownloader (`JD_LOCAL_DIALOG`), dialog in the browser (`JD_LOCAL_BROWSER`), MyJDownloader (`JD_REMOTE_MYJD`), whatever preference the user chose. The preference only decides where the manual solvers as a block are placed relative to the external solvers.
- **Exception, the order in which the solvers are started while solving a captcha** (default order, order for login captchas, see `ChallengeResponseController#getDefaultOrderRank` and `#getLoginCaptchaOrderRank`): JAntiCaptcha stays **first**. It usually needs far less than a second and may solve some very old simple captchas completely automatically, so it is worth trying first. This does not make it more important than the other solvers, it is only cheap to try.

## Hoster Selection Lists: Exclude Internal Plugins

Every dialog or list in which the user chooses a hoster (add account, buy account, account usage rules, captcha wizard, ...) must not offer plugins with `LazyPlugin.FEATURE.INTERNAL` (e.g. the offline plugin). They are no real hosters. Check it with `lazyHostPlugin.hasFeature(LazyPlugin.FEATURE.INTERNAL)`.

- `HosterChooserTableModel` (shared by the add account dialog and the captcha wizard) filters them itself, as do `BuyAction`, `NewRuleAction` and the captcha wizard (`CaptchaWizardDialog#getAddableDomains`).
- Further exclusions depend on the purpose (multihosters, captcha solvers, plugins without account support), see `NewRuleAction` for the complete list of an account related dialog.
- Not a selection for adding something: lists which only show existing plugin settings (`PluginSettingsPanel`) may still contain internal plugins.

## Base64 Decoding

Use the AppWorkUtils class `org.appwork.utils.encoding.Base64` for all Base64 handling, not `java.util.Base64`.

- Binary data (blobs, keys, hashes, serialized structures): `Base64.decode(String)` returns the raw `byte[]`. Never use `Encoding.Base64Decode(...)` for this, it returns a `String` and would mangle bytes that are not valid text.
- Text: `Base64.decodeToString(String)` (UTF-8) or `Encoding.Base64Decode(String)`.
- To search a binary blob with regex / `indexOf`, convert it with `new String(bytes, StandardCharsets.ISO_8859_1)`: every byte maps to exactly one char, so offsets stay valid.

## HTTP Header Names

When setting or reading HTTP headers, use the header name constants of `org.appwork.net.protocol.http.HTTPConstants` (e.g. `HTTPConstants.HEADER_REQUEST_ACCEPT_LANGUAGE`, `HTTPConstants.HEADER_REQUEST_REFERER`) instead of string literals like `"Accept-Language"`.
