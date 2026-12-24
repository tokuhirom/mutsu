use Test;

# An assignment to `$_` in sink context does not iterate the Seq it stores
# (#23559).

plan 10;

$_ = 'a-b';
.=split('-');
is .raku, '$(("a", "b").Seq)', '.=split leaves an itemized Seq in $_';
is .join('+'), 'a+b', '... that can still be read';

$_ = 'a-b';
$_ .= split('-');
is .join('+'), 'a+b', '$_ .= split';

$_ = Any;
$_ //= (1, 2, 3).map(* + 1);
is .join('+'), '2+3+4', '$_ //= with a Seq';

$_ = 'b a';
.=words;
.=sort;
is .join('+'), 'a+b', 'two .= in a row';

$_ = 'a-b';
is (.=split('-')).join('+'), 'a+b', 'the value of the expression is the Seq';

given 'a-b' -> $_ is copy {
    .=split('-');
    is .join('+'), 'a+b', 'a topic parameter that is a copy';
}

my @a = 'a-b', 'c-d';
.=split('-') for @a;
is @a.map(*.join('+')).join(' '), 'a+b c+d', 'the elements of an array';

my $s = 'a-b';
with $s { .=split('-') }
is $s.join('+'), 'a+b', 'the variable `with` aliases';

# A topic that is a whole array is assigned as an array.
my @w = 1, 2, 3;
given @w { .=reverse }
is-deeply @w, [3, 2, 1], 'given @w { .=reverse }';
