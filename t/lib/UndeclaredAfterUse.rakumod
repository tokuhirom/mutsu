# Used by t/modules/import-export/undeclared-routine-after-loaded-use.t.
unit module UndeclaredAfterUse;

my sub hidden-helper($x) { $x * 2 }
sub shown($x) is export { hidden-helper($x) }
sub tagged($x) is export(:extra) { $x }
constant answer is export = 42;
enum Shade is export <light dark>;
