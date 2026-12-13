use Test;

# A custom `trait_mod:<is>` on a role declared inside a routine runs once, as
# rakudo runs it once at compile time (#22078). The role's in-place
# registration repeats on every call of the routine and used to run the trait
# each time.

plan 6;

my $code = q:to/CODE/;
    multi sub trait_mod:<is>(Mu \T, :$tr!) { say "trait {T.^name}" }
    say "start";
    sub f { my role RS is tr { }; RS }
    f() for ^3;
    sub g { role RO is tr { }; RO }
    g() for ^3;
    sub h($v) { my role RP[$x] is tr { method x { $x + $v } }; class :: does RP[3] { }.new.x }
    say h($_) for 1, 2;
    CODE

my $p = run $*EXECUTABLE, '-e', $code, :out;
my @lines = $p.out.slurp(:close).lines;

is @lines.grep('trait RS').elems, 1, 'a my role trait in a routine runs once';
is @lines.grep('trait RO').elems, 1, 'an our role trait in a routine runs once';
ok @lines.first('trait RO', :k) < @lines.first('start', :k),
    'an our role trait in a routine runs at compile time';
is @lines.grep('trait RP').elems, 1, 'a parametric my role trait in a routine runs once';
is @lines[*-2], '4', 'the role method sees the first call';
is @lines[*-1], '5', 'the role method sees the second call';
