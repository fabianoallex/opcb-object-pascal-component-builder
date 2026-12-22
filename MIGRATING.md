# Migrating to OPCB 1.0

**Português**: veja [MIGRATING_PT.md](MIGRATING_PT.md)

OPCB 0.9 marks as `deprecated` everything that 1.0 removes, and adds what
replaces it. Move to 0.9 first: the compiler then lists each call to change
(Delphi: `W1000 Symbol '...' is deprecated`; FPC: `Warning: Symbol "..." is
deprecated`), and the message names the replacement. Once 0.9 builds with no
such warning, 1.0 builds too.

## What changes

| Deprecated in 0.9, removed in 1.0 | Use instead | Behaves the same? |
|---|---|---|
| `Break` | `BreakLine` or `BreakColumn` | Yes, once you pick the right one (below) |
| `Break(AIncTopOrLeft)` | `BreakLine(AIncTop)` or `BreakColumn(AIncLeft)` | Yes, same as above |
| `SetControlHeight(H)` | `SetDefaultHeight(H)` | **No**, see below |
| `SetControlWidth(W)` | `SetDefaultWidth(W)` | **No**, see below |
| `SetControlWidthAndHeight(W, H)` | `SetDefaultWidthAndHeight(W, H)` | **No**, see below |
| `UnsetControlHeight` / `UnsetControlWidth` / `UnsetControlWidthAndHeight` | `UnsetDefaultHeight` / `UnsetDefaultWidth` / `UnsetDefaultWidthAndHeight` | Yes |
| `TControlBuilder...SetOwnerAndParent(O, P)` (on a **builder**) | `WithOwnerAndParent(O, P)` | Yes |
| `SiblingSubLevelWithBreak(...)` (deprecated since 0.1) | `SiblingSubLevel(..., True)` | Yes |
| `TControlCreator.WithOwnerAndParent`, `.WithParent`, `TComponentCreator.WithOwner`, `TMenuCreator.WithOwner` (deprecated since 0.1) | `SetOwnerAndParent`, `SetParent`, `SetOwner` | Yes |

The rule behind the names: a **builder** configures the object it builds with
`With*`; a **creator** configures its own state with `Set*`.

## `Break`: which one it was

`Break` calls `BreakLine` when the current level's `Direction` is
`cpdHorizontal` (the default) and `BreakColumn` when it is `cpdVertical`. So:

- no `SetDirection` before it on that level, or `SetDirection(cpdHorizontal)`:
  write `BreakLine`;
- after `SetDirection(cpdVertical)` on that level: write `BreakColumn`, the
  same as today. If you meant "a new line below", `BreakLine` is what you
  wanted all along.

A level starts with its parent's direction: `SubLevel(cpdVertical)` and
`SetDirection` on a parent level count too.

`SiblingSubLevel(..., ABreak = True)` keeps breaking by the direction: nothing
to change there.

## `SetControlHeight` → `SetDefaultHeight`: two differences

`SetDefaultHeight(H)` is `SetDefaultProp(TControl, 'Height', H)`. Compared
with `SetControlHeight(H)`:

1. **The builder's own size wins.** Outside a grid, `SetControlHeight` forced
   its height even over a `WithHeight` on the builder. With
   `SetDefaultHeight`, a control whose builder sets a height keeps it. Look for
   `WithHeight`/`WithWidth`/`WithWidthAndHeight` (or `WithProp('Height', ...)`)
   on the same level: those controls change size after the move. Inside a grid
   nothing changes: the builder's size already won there.
2. **Sub-levels inherit it.** `SetControlHeight` applied to its own level only
   (each `SubLevel` started without it); `SetDefaultHeight` reaches the
   controls of every nested `SubLevel` too, unless they set their own. If a
   sub-level must not get it, call `UnsetDefaultHeight` at its start.

Also: a `SetDefaultProp` default for a closer class (`SetDefaultProp(TEdit,
'Height', 16)`) wins over `SetDefaultHeight`, which is a default for
`TControl`. `SetControlHeight` beat every default.

## New in 0.9, optional

- `TControlBuilder.New<T>(out ARef: T; const AName = '')` (also on
  `TComponentBuilder`, `TMenuBuilder`, `TMenuItemBuilder`): the class comes
  from the variable's type, so a mismatch is a compile error.
  `TControlBuilder.Create(TButton, AnEdit)` compiles and fails at run time;
  `TControlBuilder.New(AnEdit)` can't be wrong. Delphi infers `T`; on FPC 3.2.2
  write `TControlBuilder.specialize New<TEdit>(AnEdit)`. The untyped
  `Create(AClass, out Reference)` overloads stay in 1.0.
- `UnsetDefaultProp(AClass, APropName)`: removes one property's default.
