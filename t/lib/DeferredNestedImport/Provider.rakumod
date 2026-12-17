# ADR-21203 amendment A2.1: a module imported by another module
# (t/modules/compunit/deferred-nested-import-precomp.t).
unit module DeferredNestedImport::Provider;
sub twice(Int $x) is export { $x * 2 }
sub f is export { 'provider f' }
