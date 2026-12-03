# Fixture for t/lang/eval-use-lib-modules-load-before-check.t:
# `Alias` is bound into the export stash by code, which no source scan sees;
# `Hidden` is declared but not exported.
unit module EvalLibAheadBound;
my package EXPORT::DEFAULT { }
BEGIN EXPORT::DEFAULT::<Alias> := Int;
class Hidden { }
