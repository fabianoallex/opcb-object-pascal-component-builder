# Migrando para a OPCB 1.0

**English**: see [MIGRATING.md](MIGRATING.md)

A OPCB 0.9 marca como `deprecated` tudo o que a 1.0 remove e traz o que
substitui cada coisa. Passe primeiro para a 0.9: o compilador lista cada
chamada a trocar (Delphi: `W1000 Symbol '...' is deprecated`; FPC: `Warning:
Symbol "..." is deprecated`), e a mensagem diz o substituto. Quando a 0.9
compilar sem nenhum desses avisos, a 1.0 também compila.

## O que muda

| Deprecated na 0.9, removido na 1.0 | Use no lugar | Mesmo comportamento? |
|---|---|---|
| `Break` | `BreakLine` ou `BreakColumn` | Sim, escolhendo o certo (abaixo) |
| `Break(AIncTopOrLeft)` | `BreakLine(AIncTop)` ou `BreakColumn(AIncLeft)` | Sim, idem |
| `SetControlHeight(H)` | `SetDefaultHeight(H)` | **Não**, veja abaixo |
| `SetControlWidth(W)` | `SetDefaultWidth(W)` | **Não**, veja abaixo |
| `SetControlWidthAndHeight(W, H)` | `SetDefaultWidthAndHeight(W, H)` | **Não**, veja abaixo |
| `UnsetControlHeight` / `UnsetControlWidth` / `UnsetControlWidthAndHeight` | `UnsetDefaultHeight` / `UnsetDefaultWidth` / `UnsetDefaultWidthAndHeight` | Sim |
| `SetOwnerAndParent(O, P)` num **builder** | `WithOwnerAndParent(O, P)` | Sim |
| `SiblingSubLevelWithBreak(...)` (deprecated desde a 0.1) | `SiblingSubLevel(..., True)` | Sim |
| `TControlCreator.WithOwnerAndParent`, `.WithParent`, `TComponentCreator.WithOwner`, `TMenuCreator.WithOwner` (deprecated desde a 0.1) | `SetOwnerAndParent`, `SetParent`, `SetOwner` | Sim |

A regra por trás dos nomes: um **builder** configura o objeto que constrói com
`With*`; um **creator** configura o próprio estado com `Set*`.

## `Break`: qual dos dois ele era

O `Break` chama `BreakLine` quando a `Direction` do level corrente é
`cpdHorizontal` (o padrão) e `BreakColumn` quando é `cpdVertical`. Então:

- sem `SetDirection` antes dele naquele level, ou com
  `SetDirection(cpdHorizontal)`: escreva `BreakLine`;
- depois de `SetDirection(cpdVertical)` naquele level: escreva `BreakColumn`,
  que é o que acontece hoje. Se a intenção era "uma linha nova abaixo", o
  certo sempre foi `BreakLine`.

Um level começa com a direção do pai: `SubLevel(cpdVertical)` e um
`SetDirection` no level pai também contam.

O `SiblingSubLevel(..., ABreak = True)` continua quebrando pela direção: nada a
trocar ali.

## `SetControlHeight` → `SetDefaultHeight`: duas diferenças

`SetDefaultHeight(H)` é `SetDefaultProp(TControl, 'Height', H)`. Comparado com
`SetControlHeight(H)`:

1. **O tamanho do próprio builder vence.** Fora de grid, o `SetControlHeight`
   forçava a altura por cima até de um `WithHeight` do builder. Com o
   `SetDefaultHeight`, um controle cujo builder define altura fica com ela.
   Procure `WithHeight`/`WithWidth`/`WithWidthAndHeight` (ou `WithProp('Height',
   ...)`) no mesmo level: esses controles mudam de tamanho com a troca. Dentro de
   grid nada muda: lá o tamanho do builder já vencia.
2. **Os sub-levels herdam.** O `SetControlHeight` valia só no próprio level
   (cada `SubLevel` começava sem ele); o `SetDefaultHeight` chega também aos
   controles de todo `SubLevel` aninhado, a menos que definam o seu. Se um
   sub-level não deve recebê-lo, chame `UnsetDefaultHeight` no começo dele.

Além disso: um default de `SetDefaultProp` para uma classe mais próxima
(`SetDefaultProp(TEdit, 'Height', 16)`) vence o `SetDefaultHeight`, que é um
default para `TControl`. O `SetControlHeight` vencia qualquer default.

## Novidades da 0.9, opcionais

- `TControlBuilder.New<T>(out ARef: T; const AName = '')` (também em
  `TComponentBuilder`, `TMenuBuilder`, `TMenuItemBuilder`): a classe vem do tipo
  da variável, então um tipo errado é erro de compilação.
  `TControlBuilder.Create(TButton, UmEdit)` compila e falha em runtime;
  `TControlBuilder.New(UmEdit)` não tem como errar. O Delphi infere o `T`; no FPC
  3.2.2 escreva `TControlBuilder.specialize New<TEdit>(UmEdit)`. Os overloads sem
  tipo `Create(AClass, out Reference)` continuam na 1.0.
- `UnsetDefaultProp(AClass, APropName)`: remove o default de uma propriedade.
