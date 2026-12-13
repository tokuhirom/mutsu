use v6;
use Test;

# A named alias `:v(:@vector)` called by its long name with a Scalar that
# holds a Seq binds the Seq's elements, exactly as the short name does
# (Math::DistanceFunctions' `norm(:v(:@vector))` called as `vector => $s`).

plan 4;

sub n(:v(:@vector)!) { @vector.raku }
my $s = (1, 2, 3).map(* + 0);
is n(vector => $s), '(1, 2, 3)', 'long alias name with a Scalar holding a Seq';
is n(v => $s), '(1, 2, 3)', 'short name with the same Scalar';
my @a = 1, 2, 3;
is n(vector => @a), '[1, 2, 3]', 'long alias name with an Array';

sub w(:v(:@vector)!) { [+] @vector }
is w(vector => $s), 6, 'the bound elements reduce';
