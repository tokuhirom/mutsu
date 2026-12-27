use Test;

# `$x ~~ 3` and `$x ~~ 'a'` in a block, for every kind of left side.

plan 38;

class Numified { method Numeric { 3 }; method Str { 'x' } }

my &three = -> $a { $a ~~ 3 };
my &not-three = -> $a { $a !~~ 3 };
my &x = -> $a { $a ~~ 'x' };
my &not-x = -> $a { $a !~~ 'x' };

is three(3), True, 'an Int equal to the literal';
is three(4), False, 'another Int';
is three('3'), True, 'a Str that reads as the number';
is three('x'), False, 'a Str that is no number';
is three(3.0), True, 'a Rat';
is three(3e0), True, 'a Num';
is three(<3>), True, 'an allomorph';
is three([1, 2, 3]), True, 'a list counts its elements';
is three(any(2, 3)), True, 'a junction with the number';
is three(all(2, 3)), False, 'a junction without it';
is three(Any), False, 'an undefined value';
is three(Numified.new), True, 'an object is asked for its number';
is not-three(3), False, 'negated, equal';
is not-three(4), True, 'negated, different';
is not-three(Numified.new), False, 'negated, an object';

is x('x'), True, 'a Str equal to the literal';
is x('y'), False, 'another Str';
is x(3), False, 'an Int against a Str';
is x(Numified.new), True, 'an object is asked for its text';
is x(Str), False, 'a type object';
is x(any <x y>), True, 'a junction of strings';
is not-x('x'), False, 'negated, equal text';
is not-x('y'), True, 'negated, different text';

is three(2 ** 70), False, 'a large Int';
is (-> $a { $a ~~ 1180591620717411303424 })(2 ** 70), True, 'a large literal';

# The left side may be a variable that is read or bound elsewhere.
my $outer = 3;
is { $outer ~~ 3 }(), True, 'a captured variable';
$outer = 4;
is { $outer ~~ 3 }(), False, 'a captured variable after a store';
my int $native = 3;
is $native ~~ 3, True, 'a native variable';
my $bound := $outer;
is $bound ~~ 4, True, 'a bound variable';

# The topic and the match variable stay the caller's.
sub around() {
    'zzq' ~~ /q/;
    $_ = 'topic';
    my @got = three(3), x('x'), three(4);
    is @got, (True, True, False), 'three calls in a sub';
    is ~$/, 'q', 'the match variable is untouched';
    is $_, 'topic', 'the topic is untouched';
}
around;

is (1, 3, 5, 3).grep({ $_ ~~ 3 }), (3, 3), '.grep with an Int';
is <a x b>.grep({ $_ ~~ 'x' }), ('x',), '.grep with a Str';
is (1, 3).map({ $_ ~~ 3 ?? 'yes' !! 'no' }), <no yes>, 'the answer in a condition';

# A block that answers with a Match.
is <ab cd eb>.grep({ $_ ~~ /b/ }), <ab eb>, '.grep with a regex';
is <ab cd eb>.first({ $_ ~~ /e./ }), 'eb', '.first with a regex';
is <a1 b2>.map({ $_ ~~ /\d/ }).map(~*), <1 2>, '.map to the matches';
