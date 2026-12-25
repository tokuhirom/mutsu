use v6;
use Test;

# What a numeric directive reads from an argument that is no plain number: an
# integer directive asks for `.Int`, a float one for `.Numeric`, and a value
# that has no such number is refused rather than printed as 0 (#23399).

plan 33;

class WithInt     { method Int     { 7 } }
class WithNumeric { method Numeric { 8.6 } }
class Neither     { }

is sprintf('%d', WithInt.new), '7', 'an integer directive asks an object for .Int';
is sprintf('%.1f', WithNumeric.new), '8.6', 'a float directive asks it for .Numeric';
is sprintf('%d', WithNumeric), '8', 'a type object is asked for .Numeric, truncated';
is (quietly sprintf('%d', WithInt)), '0', 'a type object is not asked for .Int';

sub refused($directive, Mu \value, $type, $what = $type) {
    throws-like { sprintf($directive, value) }, X::Str::Sprintf::Directives::BadType,
        "$directive refuses $what",
        message => *.starts-with("Directive $directive not applicable for value of type $type");
}
refused '%f', WithInt.new, 'WithInt', 'an object without .Numeric';
refused '%d', WithNumeric.new, 'WithNumeric', 'an object without .Int';
refused '%d', Neither.new, 'Neither';
refused '%x', (a => 1), 'Pair';
refused '%f', v1.2, 'Version';
refused '%d', DateTime.new(0), 'DateTime';
refused '%d', 3+4i, 'Complex';
refused '%f', 3+4i, 'Complex';
refused '%d', NaN, 'Num', 'NaN';
refused '%d', Inf, 'Num', 'Inf';
refused '%c', -3, 'Int', 'a negative code point';
refused '%d', Buf.new(1, 2), 'Buf';
refused '%d', Mu, 'Mu';

is sprintf('%d', 3+0i), '3', 'a real Complex is its number';
is sprintf('%d', $[1, 2]), '2', 'an itemized array is its element count';
is sprintf('%d', set(1, 2)), '2', 'and so is a Set';
is sprintf('%f', True), '1.000000', 'a Bool under %f';
is sprintf('%d', Less), '-1', 'an enum value is its number';
is sprintf('%.1f', Less), '-1.0', 'also under %f';

is sprintf('%.0f', 2**70), '1180591620717411300000', '%f of a big integer';
is sprintf('%e', 10**25), '1.000000e+25', '%e of a big integer';
is sprintf('%g', 2**64), '1.84467e+19', '%g of a big integer';
is sprintf('%d', 1e22), '10000000000000000000000', '%d of a Num beyond 64 bits';
is sprintf('%f', 1/0), 'Inf', '%f of a zero-denominator Rat';
is sprintf('%f', <-1/0>), '-Inf', 'and of a negative one';

is (1, True).fmt('%.1f'), '1.0 1.0', '.fmt converts its items the same way';
is { a => [1, 2] }.fmt('%s %d'), 'a 2', 'and the value of a pair';
is (1, (2, True)).fmt('%d'), '1 2 1', 'and nested items';
throws-like { (1, 3+4i).fmt('%d') }, X::AdHoc, message => /^'Directive d not applicable'/,
    '.fmt refuses an item without a number';

# vim: expandtab shiftwidth=4
