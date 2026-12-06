# A module's source-order multi reuses its hoisted candidate

A compiled module mainline registers each sub in its hoist prologue and again
at the declaration's source position. For a plain static multi, the second
registration derived the same `FunctionDef` even when the exact candidate
from the hoist pass still occupied every registry key.

The source-order pass now reuses that candidate when its keys still hold the
same objects and its type names resolve identically. It continues to perform
the source-order export, visibility and lexical-capture work. Dynamic names,
custom traits, altered type aliases, nested scopes and changed registry
entries take the ordinary registration path.

On a warm precompiled `use Test` with a non-incremental profiling build,
callgrind's inclusive sub-registration cost fell from 7.23M to 6.44M
instructions. The module's total fell from 26.83M to 26.05M. This is one
slice of #19845; its remaining registration and export work still needs the
proposed guarded effect replay in ADR-19845.
