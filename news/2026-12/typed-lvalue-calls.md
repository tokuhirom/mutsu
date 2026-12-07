# Typed write-through calls

Write-through assignments through methods, named routines and callables now
use a typed expression in the internal AST. The parser, RakuAST lowering and
compiler share one representation for all six forms. Precompiled modules use
a new cache format so older expression trees cannot be misread.
