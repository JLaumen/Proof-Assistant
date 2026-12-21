# Revision history for racc-proof-assistant

## 1.1.0 -- 2026-12-22

* New tactic `auto`, which searches for a proof of the current goal and shows the search as an animation. It finds a proof, written as ordinary tactics, or reports that there is none. Very large searches are given up.
* In a terminal, the screen is cleared after every input, so that only the current goal shows. Errors and help appear below the goal. Output to files and pipes still scrolls.
* The formulas of a goal and its hypotheses are aligned, and so are the columns of the help messages.

## 1.0.0 -- 2026-12-21

First stable release: an interactive proof assistant for intuitionistic propositional logic.

* Formulas in ASCII or Unicode, with errors that point at the input and suggest a fix.
* Eleven tactics that work on named hypotheses, enough to prove every constructively valid formula.
* Step-by-step undo, and the full proof script once a proof is complete.
* A small LCF-style kernel that checks every proof.
