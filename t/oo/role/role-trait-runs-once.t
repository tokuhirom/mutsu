use Test;

# A custom `trait_mod:<is>` on a role declaration runs once (#22071). It used
# to run a second time: once for the hoisted forward registration, before the
# unit's lexicals existed, and again in place.

plan 4;

my $code = q:to/CODE/;
    multi sub trait_mod:<is>(Mu \T, :$tr!) { say "trait {T.^name}" }
    say "start";
    role R1 is tr { }
    my role R2 is tr { has $.a }
    role RP[$x] is tr { }
    say R2.new(a => 5).a;
    CODE

my $p = run $*EXECUTABLE, '-e', $code, :out;
my @lines = $p.out.slurp(:close).lines;

is @lines.grep('trait R1').elems, 1, 'a role trait runs once';
is @lines.grep('trait R2').elems, 1, 'a my role trait runs once';
is @lines.grep('trait RP').elems, 1, 'a parametric role trait runs once';
is @lines.tail, '5', 'the my role still works';
