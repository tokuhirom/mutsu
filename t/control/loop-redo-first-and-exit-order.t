use v6;
use Test;

# #25076: `redo` in the callback of `.map` and the like, `FIRST` in `given`
# and `with`, the order of LEAVE and NEXT, UNDO of a block that a `return`
# leaves, and comparators.

plan 52;

my @log;
sub log(&code) { @log = (); code(); @log.join(' ') }

{
    my $n = 0;
    is-deeply (1..3).map({ redo if $_ == 2 && !$n++; $_ }).List, (1, 2, 3), 'redo in .map';
    $n = 0;
    is-deeply (1..3).map(-> $x { redo if $x == 2 && !$n++; $x }).List, (1, 2, 3), '... with a parameter';
    $n = 0;
    is-deeply (1..4).map(-> $x, $y { redo if $x == 1 && !$n++; $x + $y }).List, (3, 7), '... with two';
    $n = 0;
    is-deeply (1..Inf).map({ redo if $_ == 2 && !$n++; $_ }).head(3).List, (1, 2, 3), '... of an endless list';
    $n = 0;
    is-deeply (1..3).map({ redo if $_ == 2 && !$n++; next if $_ == 2; $_ }).List, (1, 3), '... then next';
    $n = 0;
    my @a = 1..3;
    is-deeply @a.map({ $_++; redo if $_ == 3 && !$n++; $_ }).List, (2, 4, 4), 'the element keeps what the block did';
    is-deeply @a, [2, 4, 4], '... in the array too';
    $n = 0;
    is-deeply (1..3).deepmap({ redo if $_ == 2 && !$n++; $_ }), (1, 2, 3), 'redo in .deepmap';
    $n = 0;
    is-deeply (1..3).nodemap({ redo unless $n++; $_ }), (1, 2, 3), 'redo in .nodemap';
    $n = 0;
    is-deeply (1..3).duckmap({ redo unless $n++; $_ }), (1, 2, 3), 'redo in .duckmap';
}

is log({ given 2 { FIRST @log.push('F'); @log.push($_) } }), 'F 2', 'FIRST in given';
is log({ for 1, 2 { given $_ { FIRST @log.push('F'); @log.push($_) } } }), 'F 1 F 2', '... on every entry';
is log({ with 2 { FIRST @log.push('F'); @log.push(5) } }), 'F 5', 'FIRST in with';
is log({ without Any { FIRST @log.push('F'); @log.push(5) } }), 'F 5', 'FIRST in without';
is log({ my $x = do given 2 { FIRST @log.push('F'); $_ + 1 }; @log.push($x) }), 'F 3', 'FIRST in do given';

{
    my $i;
    is log({ $i = -1; while ++$i < 3 { LEAVE @log.push('V'); NEXT @log.push('N'); next if $i == 1; @log.push($i) } }),
        '0 V N V N 2 V N', 'while: LEAVE, then NEXT';
    is log({ $i = -1; until ++$i >= 3 { LEAVE @log.push('V'); NEXT @log.push('N'); next if $i == 1; @log.push($i) } }),
        '0 V N V N 2 V N', 'until';
    is log({ loop ($i = 0; $i < 3; $i++) { LEAVE @log.push('V'); NEXT @log.push('N'); next if $i == 1; @log.push($i) } }),
        '0 V N V N 2 V N', 'loop';
    is log({ for ^3 { LEAVE @log.push('V'); NEXT @log.push('N'); next if $_ == 1; @log.push($_) } }),
        '0 V N N V 2 V N', 'for: NEXT first when next ends the iteration';
}

sub from-given { given 2 { UNDO @log.push('U'); KEEP @log.push('K'); return 9 } }
sub from-if    { if 1 { UNDO @log.push('U'); KEEP @log.push('K'); return 9 } }
sub from-block { { UNDO @log.push('U'); KEEP @log.push('K'); return 9 } }
sub from-body  { UNDO @log.push('U'); KEEP @log.push('K'); return 9 }
is log({ from-given }), 'U', 'return out of given runs its UNDO';
is log({ from-if }), 'U', '... of if';
is log({ from-block }), 'U', '... of a bare block';
is log({ from-body }), 'K', 'return is the success of the routine itself';

is (3, 1, 2).max({ $^a.Str lt $^b.Str }), 3, 'max: a Bool is no Order';
is (1, 3, 2).max({ $^a - $^b }), 1, '... nor is a number';
is-deeply (1, 3, 2).maxpairs({ $^a > $^b }).List, (0 => 1,), 'maxpairs';
is-deeply ("3", "10", "2").sort({ $^a <=> $^b }).List, ("2", "3", "10"), 'sort: <=> compares strings as numbers';
is-deeply (a => "3", b => "10").sort({ $^b.value <=> $^a.value }).List, (b => "10", a => "3"), '... and what a method answers';
throws-like { <a B c>.sort({ $^b <=> $^a }).eager }, X::Str::Numeric, '... and dies for text that is no number';

grammar G { token TOP { "(" ~ ")" \w+ }; method FAILGOAL($goal) { die "goal $goal" } }
nok G.subparse("ab"), 'no FAILGOAL when the opening text does not match';
is (grammar { token TOP { \w+ } }).subparse("ab cd", :c(3)).Str, 'ab', 'subparse has no :c';

{
    my $n = 0;
    is-deeply (1..3).map(-> Int $x { redo if $x == 2 && !$n++; $x }).List, (1, 2, 3), 'redo with a typed parameter';
    $n = 0;
    is-deeply (1..3).grep(-> Int $x { redo if $x == 2 && !$n++; $x > 1 }).List, (2, 3), '... in .grep';
    $n = 0;
    is-deeply (1..Inf).grep({ redo if $_ == 2 && !$n++; $_ %% 2 }).head(2).List, (2, 4), '... in .grep of an endless list';
    $n = 0;
    is (1..3).first(-> Int $x { redo if $x == 1 && !$n++; $x > 1 }), 2, '... in .first';
}

is log({ @log.push: do given 2 { FIRST @log.push: 'F'; LEAVE @log.push: 'L'; $_ + 1 } }), 'F L 3', 'phasers of do given';
is log({ do given 2 { UNDO @log.push: 'U'; KEEP @log.push: 'K'; Nil } }), 'U', '... judged by its value';
dies-ok { my $x = do given 2 { PRE { $_ == 3 }; 1 } }, '... with a PRE';
is log({ given 2 -> $z { ENTER @log.push: "E$z"; LEAVE @log.push: "L$z"; @log.push: $z } }), 'E2 2 L2',
    'the parameter of given in ENTER';
is log({ with 2 -> $z { FIRST @log.push: "F$z"; @log.push: $z } }), 'F2 2', '... of with, in FIRST';
is log({ given 2 -> $z is copy { ENTER $z++; @log.push: $z } }), '3', '... is copy';
is log({ given 2 -> $z { PRE { $z == 2 }; @log.push: $z } }), '2', '... in PRE';
is log({ @log.push: do given 2 { POST { $_ == 3 }; $_ + 1 } }), '3', 'POST in given has the value of the block';

{
    my $n = 0;
    is-deeply (1, { redo if $_ == 2 && !$n++; $_ + 1 } ... 4).List, (1, 2, 3, 4), 'redo in the block of a sequence';
}

is log({ given 2 { KEEP @log.push: 'K'; UNDO @log.push: 'U'; $_ + 1 }; 1 }), 'K', 'KEEP of a given whose value nobody takes';
is log({ given 2 { KEEP @log.push: 'K'; (1..2).map({ @log.push: $_ }) }; 1 }), 'K', '... which is not sunk then';
is log({ if 2 { LEAVE @log.push: 'L'; (1..2).map({ @log.push: $_ }) }; 1 }), '1 2 L', 'an if with LEAVE sinks its value first';
is log({ { LEAVE @log.push: 'L'; (1..2).map({ @log.push: $_ }) }; 1 }), '1 2 L', '... and so does a bare block';

{
    my @l;
    is (do for 1..2 { NEXT { }; @l.push($_) }).raku, '([1, 2], [1, 2])', 'a loop with a phaser collects a list unitemized';
    is (do for 1..2 { KEEP { }; $_, 5 }).flat.elems, 4, '... which .flat takes apart';
    is (do for 1..2 { LEAVE { }; @l = $_, 3 }).raku, '([2, 3], [2, 3])', '... from an assignment to an array';
    is (do for 1..2 { POST { $_ }; (1..3).map(* + 1) }).flat.elems, 6, '... and a Seq';
}
