# Changelog

## v0.9.0 - unreleased

The bridge to 1.0: everything 1.0 removes is now `deprecated`, next to what
replaces it. Code that builds on 0.3 builds on 0.9, with warnings that name
the replacement. See [MIGRATING.md](MIGRATING.md).

### Deprecated (removed in 1.0)

- **`Break` and `Break(AIncTopOrLeft)`**: use `BreakLine` or `BreakColumn`.
  `Break` picks one by the level's `Direction`, which surprised callers after a
  `SetDirection(cpdVertical)`. `SiblingSubLevel(..., ABreak = True)` keeps that
  behavior.
- **`SetControlHeight`/`SetControlWidth`/`SetControlWidthAndHeight` and their
  `Unset*`**: use `SetDefaultHeight`/`SetDefaultWidth`/`SetDefaultWidthAndHeight`.
  They are the one place where a level setting beat the builder's own size
  (outside a grid), and sub-levels didn't inherit them. The replacement follows
  the `SetDefaultProp` rules. That changes behavior where a builder sets its
  own size, and in nested sub-levels. So the replacement is a rename callers
  make on purpose, not an alias.
- **`SetOwnerAndParent` on builders**: use `WithOwnerAndParent`, again the fluent
  name. Naming rule from 0.9 on: builders `With*`, creators `Set*`.

### Added

- **`SetDefaultHeight`, `SetDefaultWidth`, `SetDefaultWidthAndHeight`,
  `UnsetDefaultHeight`, `UnsetDefaultWidth`, `UnsetDefaultWidthAndHeight`** on
  `TControlCreator`: `SetDefaultProp(TControl, 'Height'/'Width', ...)`, where
  a second call replaces the first.
- **`UnsetDefaultProp(AClass, APropName)`**: removes one property's default.
- **`New<T>(out ARef: T; const AName = '')`** on `TControlBuilder`,
  `TComponentBuilder`, `TMenuBuilder` and `TMenuItemBuilder`: the class comes
  from the variable's type, so `New<TButton>(AnEdit)` is a compile error where
  `Create(TButton, AnEdit)` failed at run time. Delphi infers `T`; FPC 3.2.2
  needs `specialize New<TEdit>(AnEdit)`.
- `MIGRATING.md` / `MIGRATING_PT.md`.

### Changed

- **In a grid, a `SetDefaultProp` default for `Width`/`Height` is now the size a
  control is placed in its cell with** when the grid doesn't stretch that
  dimension and neither the builder nor `SetControlHeight`/`SetControlWidth`
  give one. Until now those two names were skipped in a grid. A stretched
  dimension still takes the cell's size.

### Not in 0.9, unlike the plan

- Splitting `OPCB.pas` into several units. A class helper is only in scope
  where its unit is in `uses`, so moving `TControlCreatorHelper` out of the
  `OPCB` unit would take the fluent API away from code that only uses `OPCB`.
- An options record for `SubLevel`. It has 4 overloads with default
  parameters: none of the explosion that `SiblingSubLevel`'s options record
  fixed.

### Tests

- 14 new tests in both suites: Lazarus 259, Delphi 253, 0 failures, 0 leaks.
  The four FMX examples compile (Win32).
- The README said 243/237 tests for v0.3.0; it had 245/239.

## v0.3.0 - 2026-12-22

Infrastructure for the road to 1.0: nothing in the public API changes.

### Added

- **Lazarus package `packages/opcb_pkg.lpk`** (runtime only, needs the LCL).
  A Lazarus project can now depend on OPCB as a package instead of a search
  path. It is named `opcb_pkg` because Lazarus generates a unit with the
  package's name, and `opcb` collides with the `OPCB` unit. Delphi still uses
  the search path.
- **`OPCB_VERSION`** (`'0.3.0'`) and `OPCB_VERSION_MAJOR`/`_MINOR`/`_PATCH` in
  the `OPCB` unit. A test in each suite checks that they match the version in
  `opcb_pkg.lpk`.
- **CI on GitHub Actions** (`.github/workflows/ci.yml`): Ubuntu 24.04,
  Lazarus 3.0, FPC 3.2.2, GTK2 under xvfb. It runs the FPCUnit suite, then
  builds the package, the GUI test runner and the nine Lazarus examples. The
  Delphi suite stays manual (Community Edition can't build headless).

### Fixed

- `OPCB.Builders.pas` sets `{$mode objfpc}` itself, like the other two units.
  It uses `specialize` and didn't compile in a project built in Delphi mode.
- Compiling `OPCB.pas` on Delphi no longer prints two W1000 warnings: two
  deprecated `SiblingSubLevelWithBreak` overloads called another deprecated
  one. They now call `SiblingSubLevel<TControl>(..., True)` directly.

### Tests

- **The Lazarus suite fails on memory leaks** (heaptrc), like the Delphi one
  (FastMM). `tests/Lazarus/run-tests.sh` builds and runs it and fails if
  heaptrc reports unfreed memory. It found 53 blocks right away, all from six
  tests that never freed a standalone builder (the caller owns one built
  outside a creator). The tests now free it.
- 2 new tests in both suites (the version checks): 245 on Lazarus, 239 on
  Delphi, 0 failures, 0 leaks.
- The four FMX examples were compiled (Win32) against the current sources.
  FMX still has no automated suite; the README now says so.

### Docs

- `Break` documents which way it goes: `BreakLine` with `cpdHorizontal` (the
  default), `BreakColumn` with `cpdVertical`, so after
  `SetDirection(cpdVertical)` it starts a new column to the right.
- New note: whatever changes a control's size (`Caption`, `Width`, the
  font...) goes on the builder or its setup callback. Set through the
  `out Reference` variable after `Add`, it doesn't move what comes next.
- READMEs: test counts updated, how to install the package, FMX status.

## v0.2.0 - 2026-10-28

### Added

- **Per-class default properties: `SetDefaultProp`/`UnsetDefaultProps`.**
  `SetDefaultProp(AClass, APropName, AValue)` registers a property value applied
  to every control of that class or a descendant added afterwards, unless its
  builder sets that property itself (through a typed method like `WithHeight` or
  through `WithProp`). When defaults for several classes match, the closest class
  wins; for the same class, the last one registered wins. Defaults belong to the
  current level: nested `SubLevel`s inherit them, and ones set inside a `SubLevel`
  don't leak back after `SuperLevel`. `UnsetDefaultProps(AClass)` removes the
  defaults registered for exactly that class.
- `Name`, `Tag`, `Owner`, `Parent` and `OnClick` are never applied as defaults. In
  a grid, `Width`, `Height`, `Top`, `Left` and `Align` are skipped too, because the
  grid computes them.
- `SetControlHeight`/`SetControlWidth` still win over a `SetDefaultProp` default
  for `Height`/`Width`.

### Tests

- 22 new tests in both suites (DUnitX for the VCL, FPCUnit for the LCL).

## v0.1.0 - 2026-10-28

First tagged version. Everything up to commit `b61c993` plus the two fixes below,
both found by pascal-agenda-faa (a desktop client whose screens are built in code
with OPCB, one source for the VCL and the LCL).

### Fixed

- **A control without a height in a grid cell was placed as if it were 0 high.**
  With the default cell position (`cpCenter`) and no vertical stretch, its top
  went to the middle of the cell and its height to 0; the widgetset then gave it
  its own height (a `TEdit` 23), so it overflowed the cell, the last row went past
  the grid's bottom, and what followed the grid started over its last row. The
  same for the width.

  For each dimension a control in a cell now takes, in this order: the cell's size
  when the grid stretches that dimension; the builder's size; the level's default
  size (`SetControlHeight`/`SetControlWidth`); the control's own size once it's
  built. It is then positioned in the cell (`GridCellPosition`) from that size.

  Both options considered are used, as a chain, because each covers a case the
  other doesn't: the default size, applied before the cell rect is computed, is
  what a form usually wants (every edit the same height) and gives an exact layout;
  the control's own size covers a control with neither (its class default or its
  `AutoSize`, which differ between the VCL and the LCL, so OPCB can't guess them
  up front and reads them after building the control).

  Related changes:
  - The default size no longer resizes a control after it was placed in a cell, and
    never overrides a stretched dimension. In a cell the builder's size wins over
    the default (outside a grid the default still replaces it, as before).
  - The default size set on the level `GridInit` is called on now reaches the grid's
    controls (the grid's internal level used to start without one).
  - After `GridFinish`, what follows in the outer level (after a `Break`/`BreakLine`
    too) starts past the grid's occupied cells. It used to follow the grid's
    controls measured from the first one's top, which put the next line over the
    grid when the controls didn't fill their cells.

- **`RecalcParentHeight`/`RecalcParentWidth`/`RecalcParentSize` set the parent's
  outer size.** The controls' coordinates are relative to the client area, but a
  VCL form's `Height`/`Width` include its caption and borders: a `bsDialog` form
  came out 39 pixels short on Windows 11, cutting the bottom row of buttons. A
  panel with a window border (`BorderStyle = bsSingle`) had the same problem on the
  VCL and the LCL. They now set `ClientHeight`/`ClientWidth` (VCL and LCL). FMX is
  unchanged: there a level's parent is a `TControl`, with no non-client area.

### Tests

- New tests in both suites (DUnitX for the VCL, FPCUnit for the LCL) for both fixes.
- The Delphi test project now finds the OPCB sources through its own search path
  (`..\..\..\src`) instead of depending on the IDE's library path.
- The Lazarus console runner initializes the LCL widgetset, so tests that need a
  window handle run there too.
