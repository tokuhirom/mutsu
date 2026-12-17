use Test;

# A `$` variable passed as a custom variable trait's argument reaches the
# handler as its Scalar container, so an `is raw` named parameter can tell a
# variable from a compile-time constant (Array::Circular, #22442).

plan 6;

my @seen;
multi sub trait_mod:<is>(Variable:D \v, :$probe! is raw) {
    @seen.push: $probe.VAR.^name;
    $probe = 42 if $probe.VAR.^name eq 'Scalar';
}

my $q;
my @a is probe($q);
is @seen[0], 'Scalar', 'a named scalar argument arrives as its container';

my @c is probe(my $r);
is @seen[1], 'Scalar', 'a declared `my $r` argument arrives as its container';
is $r, 42, 'the handler assigns through the container';

my @b is probe(my $);
is @seen[2], 'Scalar', 'an anonymous `my $` argument arrives as its container';

my @d is probe(5);
is @seen[3], 'Int', 'a literal argument stays a value';

my @e is probe({ 1 });
is @seen[4], 'Block', 'a block argument stays a value';
