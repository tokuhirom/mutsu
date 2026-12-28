# Exports for t/vm/scope/redeclaring-an-imported-name.t.
unit module ImportRedeclaration;

sub one is export { 'one' }
multi sub many(Int) is export { 'many' }
proto sub family(|) is export {*}
multi sub family(Int) { 'family' }
our $value is export = 3;
our @list is export = 4, 5;
constant $fixed is export = 6;
constant &code is export = -> { 7 };
sub tagged is export(:extra) { 8 }
sub private { 9 }
module Inner { sub deep is export { 10 } }
class Holder { method taken is export { 11 } }
sub infix:<⊗>($a, $b) is export { $a * $b }
