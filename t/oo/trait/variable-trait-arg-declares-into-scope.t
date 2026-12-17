use Test;

# A `my` declared inside a variable trait's argument is declared in the
# scope of the declaration that carries the trait, whatever trait arguments
# came before it (#22490: an earlier anonymous `my $` / `my @` argument made
# the unit's undeclared-variable check reject a later `$r`).

plan 5;

multi sub trait_mod:<is>(Variable:D \v, :$probe! is raw) {
    $probe = 7 if $probe.VAR.^name eq 'Scalar';
}

my @a is probe(my $);
my @b is probe(my $r);
is $r, 7, 'a `my $r` argument after an anonymous `my $` one is declared';

my @c is probe(my @);
my @d is probe(my $s);
is $s, 7, 'a `my $s` argument after an anonymous `my @` one is declared';

my @e is probe(my $t);
is $t, 7, 'a `my $t` argument alone is declared';

$r = 1;
is $r, 1, 'the declared variable is assignable afterwards';

is EVAL('my @f is probe(my $u); $u'), 7, 'the same inside EVAL';
