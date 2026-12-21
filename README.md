# Racc Proof Assistant

```text
⠀⠀⠀⠀⢀⣠⠤⠒⠒⠒⠒⠒⠒⠤⠤⣀⣀⣀⣀⣀⡤⠤⠤⠄⠤⡤⣲⣽⡇⠀
⠀⠀⡠⠖⠉⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠉⠁⠉⠁⠀⠀⠚⠛⠿⠰⠟⣿⡇⠀
⠀⡴⠁⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⡏⠀⠀⠀⠀⠙⡄⠀
⢰⠁⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⣇⠀⢸⣿⣷⣦⡇⠀
⣼⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⢀⠀⠀⠀⠀⠀⠀⠀⠀⠀⢀⡿⠷⣄⠉⠛⠈⠀⠀
⣇⠀⠀⠀⠀⣧⠀⠀⠀⠀⠀⠈⢦⠀⠀⠀⠀⠀⠀⠀⠀⣼⣆⠀⠈⢂⠀⣀⣡⠀
⠹⣴⣿⣶⣶⣿⣆⠀⠀⠀⠀⠀⠈⣷⡀⠀⠀⠀⠀⠀⠰⠿⠿⠦⠤⠶⣷⣿⣧⣄
⠀⢻⣩⣶⣿⣾⣏⠢⠀⠀⠀⠀⠀⢻⠈⠑⢄⠀⠀⢀⠃⠀⠀⠀⠀⠀⠀⠀⠀⠀
⠀⠈⠿⢋⣥⣶⣿⣆⠑⡀⠀⠀⠀⡞⠀⠀⠈⢶⣀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀
⠀⠀⠈⢼⡿⠋⢀⣠⣵⡘⢦⣤⣬⣤⣴⣤⣄⠘⠿⠶⠄⠀⠀⠀⠀⠀⠀⠀⠀⠀
⠀⠀⠀⠀⠁⢴⣿⡟⠉⢑⡌⠉⠉⠉⠛⠳⠄⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀
⠀⠀⠀⠀⠀⠀⠙⢄⣾⡿⠃⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀
```

An interactive LCF-style proof assistant for intuitionistic propositional logic written in Haskell.

## Download

The [latest release](https://github.com/JLaumen/Proof-Assistant/releases/latest) has a binary for Linux on x86-64. It needs glibc 2.39 or newer and GMP. Unpack the archive and run `./racc-proof-assistant`.

## Building from Source

1. Install GHC and Cabal via [GHCup](https://www.haskell.org/ghcup/) (GHC 9.10+).
2. Run `make run` (or `cabal run`).
3. Enter a formula to start an interactive proof, `:help` (`:h`) for syntax, or `:quit` (`:q`) to quit.

## Formula Syntax

| Syntax | Unicode | Meaning |
| --- | --- | --- |
| `a /\ b` | `a ∧ b` | Conjunction (left-associative) |
| `a \/ b` | `a ∨ b` | Disjunction (left-associative) |
| `a -> b` | `a → b` | Implication (right-associative) |
| `a <-> b` | `a ↔ b` | Bi-implication (non-associative, desugars to `(a -> b) /\ (b -> a)`) |
| `~a` | `¬a` | Negation (desugars to `a -> False`) |
| `True` / `False` | `⊤` / `⊥` | Truth / falsehood constants |
| `a`, `P`, `x1` | — | Propositional variables (`[a-zA-Z_][a-zA-Z0-9_']*`) |
| `(a)` | — | Grouping parentheses |

Precedence (highest to lowest): `~` > `/\` > `\/` > `->` > `<->`. Formulas are printed in Unicode, with `a -> False` shown as `¬a`.

## Tactics

Tactics act on the current goal and refer to hypotheses by name. Arguments in brackets are optional; omitted names become `h1`, `h2`, and so on.

| Tactic | Effect |
| --- | --- |
| `intro [h]` | Turn goal `a -> b` into goal `b` with new hypothesis `h : a` |
| `exact h` | Close the goal with hypothesis `h` |
| `assumption` | Close the goal with any matching hypothesis |
| `apply h` | Use `h : a -> ... -> goal`, leaving each premise as a goal |
| `split` | Turn goal `a /\ b` into goals `a` and `b` |
| `left` / `right` | Turn goal `a \/ b` into goal `a` (or `b`) |
| `destruct h [x y]` | Replace `h : a /\ b` by `x : a` and `y : b`; do cases on `h : a \/ b`, with `x : a` in the first goal and `y : b` in the second; or close the goal if `h : False` |
| `trivial` | Close goal `True` (`⊤`) |
| `exfalso` | Turn any goal into goal `False` (`⊥`) |
| `have [h :] f` | Prove `f` first, then continue with new hypothesis `h : f` |
| `auto` | Search for a proof of the goal |
| `undo` | Take back the latest step |
| `:help`, `:h` | List all tactics |
| `:quit`, `:q` | Abort the current proof |

With these tactics you can prove every constructively valid propositional formula. In a terminal, the screen is cleared after every input, so that only the current goal shows. When input is piped, the output scrolls:

```text
racc> a /\ b -> b /\ a

Goal (1 of 1)
   ⊢ a ∧ b → b ∧ a

proof> intro h

Goal (1 of 1)
  h : a ∧ b
    ⊢ b ∧ a

proof> destruct h x y

Goal (1 of 1)
  x : a
  y : b
    ⊢ b ∧ a

proof> split

Goal (1 of 2)
  x : a
  y : b
    ⊢ b

proof> exact y

Goal (1 of 1)
  x : a
  y : b
    ⊢ a

proof> exact x

Proof completed!
Theorem: ⊢ a ∧ b → b ∧ a
Script:  intro h ; destruct h x y ; split ; exact y ; exact x
```

## Automatic Proofs

`auto` either solves the current goal or tells you that it has no constructive proof. In a terminal you can watch the search: each goal it looks at is shown with the steps that lead there, and dead ends are marked. Press Enter or Space to skip to the result.

The steps it finds are ordinary tactics. They become part of the proof script, so you can study them or enter them yourself, and the kernel checks them like any other proof. `undo` takes them back all at once.

Proof search can take exponentially long, so `auto` gives up after a fixed number of goals or a few seconds.

## Development

```bash
make build         # Build binary into bin/racc-proof-assistant
make test          # Run unit and QuickCheck property tests
make format        # Format Haskell sources (ormolu) and .cabal (cabal-gild)
make lint          # Run HLint
make check         # Run format-check, lint, -Werror build, and tests
```
