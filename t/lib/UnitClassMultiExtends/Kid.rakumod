use UnitClassMultiExtends::Base;
unit class UnitClassMultiExtends::Kid;
multi sub ucme(Int $n) is export { "int $n" }
our sub inside { ucme("in") ~ " " ~ &ucme.candidates.elems }
