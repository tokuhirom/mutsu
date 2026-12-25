use Test;

# The subset operators flatten the nested Lists of an operand, as `.Set` does.

plan 6;

# The value of `c`, or the name of the exception it throws.
sub e(&c) { my $r = try c(); $! ?? $!.^name !! $r }

is (e({ (1,(2,3)) (<=) (1,2,3) })).raku,
    Q｢Bool::True｣;
is (e({ (1,2,3) (>=) (1,(2,3)) })).raku,
    Q｢Bool::True｣;
is (e({ (1,(2,(3,4))) (<) (1,2,3,4,5) })).raku,
    Q｢Bool::True｣;
is (e({ (1,2,3,4,5) (>) (1,(2,(3,4))) })).raku,
    Q｢Bool::True｣;
is (e({ (1,$(2,3)) (<=) (1,2,3) })).raku,
    Q｢Bool::False｣;
is (e({ [1,[2,3]] (<=) (1,2,3) })).raku,
    Q｢Bool::False｣;
