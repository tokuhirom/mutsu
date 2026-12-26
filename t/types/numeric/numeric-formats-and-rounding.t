use Test;

plan 72;

# A method that computes throws for text that is no number; a conversion fails.
for <sqrt abs floor ceiling round truncate sign sin log exp rand conj cis is-prime chr> -> $name {
    throws-like { my $x = 'abc'."$name"(); 1 }, X::Str::Numeric, ".$name of text that is no number";
}
throws-like { my $x = 'abc'.round(2); 1 }, X::Str::Numeric, '.round with a scale';
throws-like { my $x = 'abc'.log(2); 1 }, X::Str::Numeric, '.log with a base';
throws-like { my $x = 'abc'.atan2(2); 1 }, X::Str::Numeric, '.atan2';
throws-like { my $x = 'abc' mod 2; 1 }, X::Str::Numeric, 'infix mod';
for <Int Num Rat Numeric> -> $name {
    my $x = 'abc'."$name"();
    isa-ok $x, Failure, ".$name answers a Failure";
    $x.so;
}

# The integer operators refuse what has no .Int.
throws-like { my $x = Inf +| 1; 1 }, X::Numeric::CannotConvert, 'Inf +| 1';
throws-like { my $x = 5 +< Inf; 1 }, X::Numeric::CannotConvert, '5 +< Inf';
throws-like { my $x = 5 +> NaN; 1 }, X::Numeric::CannotConvert, '5 +> NaN';
throws-like { my $x = Inf gcd 1; 1 }, X::Numeric::CannotConvert, 'Inf gcd 1';
throws-like { my $x = NaN lcm 1; 1 }, X::Numeric::CannotConvert, 'NaN lcm 1';
throws-like { my $x = '3i' +& 1; 1 }, X::Numeric::Real, 'the text of an imaginary number';
throws-like { my $x = +^'3i'; 1 }, X::Numeric::Real, 'and under +^';
is +^'1+0i', -2, 'text of a complex number without an imaginary part';

# .round of a big Num
is-deeply 1e100.round(3), 9999999999999999673361688041166912738495331858065554729179617794712958459217278626087398684554690560, 'a big Num to an Int scale';
isa-ok 1e300.round(10), Int, 'is an Int however big';
is 1e100.round(1/3).Int.chars, 101, 'to a Rat scale';
is-deeply 1e20.round(3), 99999999999999995904, 'a Num past a word';
is-deeply NaN.round(0.5), NaN, 'NaN stays NaN';
is-deeply 5.5e0.round(2), 6, 'a small Num';
is-deeply 0.34567e0.round(0.001), 0.346, 'to a Rat scale';

# A `.` with no digits is no precision, for a string or an integer.
is sprintf('%.s|%.d|%5.x|%.b|%.o|%.i', 'abc', 0, 255, 0, 0, 0), 'abc|0|   ff|0|0|0', 'an empty precision';
is sprintf('%.0s|%.0d|%.0b', 'abc', 0, 0), '||', 'a precision of zero';
is sprintf('%-05.s|%5.d', 1.0, 3), '1    |    3', 'an empty precision and a width';
is sprintf('%.f', 2.5), '3', 'an empty precision of a float is zero';
is sprintf('%.*s', -1, 'abc'), 'abc', 'a negative * precision is none for a string';
is sprintf('%.*d', -1, 5), '5', 'and for an integer';
is sprintf('%.*x', -1, 255), 'ff', 'and for a hexadecimal number';

# The argument a directive refuses is reported before the count.
throws-like { sprintf('%d %d', 'a') }, X::Str::Sprintf::Directives::BadType, 'a bad argument and too few';
throws-like { sprintf('%d', 'a', 1) }, X::Str::Sprintf::Directives::BadType, 'a bad argument and too many';
throws-like { sprintf('%d %q', 'a') }, X::Str::Sprintf::Directives::BadType, 'a bad argument before a bad directive';
throws-like { sprintf('%q %d', 'a') }, X::Str::Sprintf::Directives::Unsupported, 'a bad directive before a bad argument';
throws-like { sprintf('%d %d', 1) }, X::Str::Sprintf::Directives::Count, 'too few';

# .fmt
throws-like { (a => 1).fmt('%d') }, X::Str::Sprintf::Directives::BadType, 'Pair.fmt of a key that is no number';
throws-like { (3 => 1).fmt('%d') }, X::Str::Sprintf::Directives::Count, 'Pair.fmt with one directive';
throws-like { (a => 1, b => 2).fmt('%d') }, X::Str::Sprintf::Directives::BadType, 'a list of pairs under %d';
throws-like { (3 => 1,).fmt('%d') }, X::Str::Sprintf::Directives::Count, 'a list of a pair with a number';
throws-like { (3 => 1,).fmt('%5s') }, X::Str::Sprintf::Directives::Count, 'a list of a pair under %5s';
is (3 => 1,).fmt('<%s>'), "<3\t1>", 'a list of a pair under a bare %s';
is (3 => 1,).fmt('%d=%d'), '3=1', 'and under two directives';
throws-like { set(<a>).fmt('%d') }, X::AdHoc, 'a Set of text under %d', message => /'Directive d not applicable'/;
throws-like { {a => 1}.fmt('%d %d %d') }, X::Str::Sprintf::Directives::BadType, 'a Hash with text keys';
is {3 => 1}.fmt('%d'), '3', 'a Hash with one directive prints the keys';
throws-like { (-42).fmt('%c') }, X::AdHoc, 'a negative number is no character', message => /'Directive c not applicable'/;
throws-like { (-42).fmt('%u') }, X::AdHoc, 'nor an unsigned one', message => /'Directive u not applicable'/;
is 65.fmt('%c'), 'A', '.fmt with %c';

# .base
given 42.base(37) {
    isa-ok $_, Failure, 'a base out of range';
    my $e = .exception;
    .so;
    isa-ok $e, X::OutOfRange, 'its exception';
    is $e.what, 'base argument to base', 'its what';
    is $e.got, 37, 'its got';
    is $e.range, '2..36', 'its range';
}
given 0.5.base(3, -1) {
    my $e = .exception;
    .so;
    is $e.what, 'digits argument to base', 'a negative number of digits';
    is $e.got, -1, 'the number';
    is $e.message, 'digits argument to base out of range. Is: -1, should be in 2..36', 'the message';
}

throws-like { (a => 1).fmt('%s', '-') }, X::Multi::NoMatch, 'Pair.fmt takes no separator';
