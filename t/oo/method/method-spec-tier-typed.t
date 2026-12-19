use Test;

# Typed `my`, type and number smartmatches, `my @x`, `@!a.push`, `@!a = []`,
# `@!a.elems`, `.abs`/`.isNaN`, `OP=` and a branch the tier leaves to the
# frame, in compiled bodies of the specializing tier (ADR-22739 S3), in the
# shape of a numerical-integration rule's step. Each method runs past the
# settle point (called in sink position, as the tier is entered there); the
# results must be those of its frame, also when a frame continues the body
# (MUTSU_SPEC_STRESS=1 stops every run at its first op after an effect).

plan 12;

my constant N = 1500;

class Region {
    has &.f;
    method at(@point) { &!f(@point[0]) }
}

class Rule {
    has @.xs;
    has @.ws;
    has @.vals;
    has $.sum = 0;
    has $.err = 0;
    has $.kept = 0;
    method step($region) {
        my $acc = 0;
        my $bad = 0;
        my Bool:D $weighted = @!ws[0] ~~ Numeric:D;
        @!vals = [];
        for ^@!xs.elems -> $i {
            my @point = @!xs[$i] ~~ Numeric:D ?? @!xs[$i] !! |@!xs[$i];
            my $v = $region.at(@point);
            if $v ~~ Numeric:D && !($v.isNaN || $v ~~ Inf | -Inf) {
                @!vals.push($v);
                $acc += @!ws[$i] * $v if $weighted;
            }
            else {
                $bad += 1;
            }
        }
        $!sum = $!sum + $acc;
        $!err = $bad.abs;
        $!kept = @!vals.elems;
        self
    }
}

my $rule = Rule.new(xs => (0e0, 0.5e0, 1e0), ws => (1e0, 2e0, 1e0));
my $square = Region.new(f => -> $x { $x * $x });
$rule.step($square) for ^N;
is $rule.sum, N * 1.5e0, 'the loop accumulates through typed and plain locals';
is $rule.vals.elems, 3, '@!a = [] then @!a.push';
is $rule.kept, 3, '@!a.elems';
is $rule.err, 0, '.abs of a my';

# A value that fails the type test, NaN and Inf take the other branch.
my $odd = Region.new(f => -> $x { $x == 0.5e0 ?? NaN !! $x == 1e0 ?? Inf !! 'x' });
$rule.step($odd) for ^N;
is $rule.vals.elems, 0, 'no value kept';
is $rule.err, 3, 'every value counted as bad';

# An element that is a list takes the branch the tier leaves to the frame.
my $lists = Rule.new(xs => (0e0, (0.5e0, 9e0), 1e0), ws => (1e0, 1e0, 1e0));
$lists.step($square) for ^N;
is $lists.sum, N * 1.25e0, 'a slipped element on the frame';
is $lists.kept, 3, 'all values kept';

# A weight that is not a number: the typed `my` holds False.
my $unweighted = Rule.new(xs => (1e0,), ws => ('w',));
$unweighted.step($square) for ^N;
is $unweighted.sum, 0, 'the typed my skips the accumulation';
is $unweighted.kept, 1, 'the value is still kept';

# A held `@!vals` sees the clear and the pushes: one container.
my $held = $rule.vals;
$rule.step($square);
is $held.elems, 3, 'the attribute array is changed in place';

# A typed `my` that fails its check is the frame's error.
class Strict {
    method m($x) { my Int:D $n = $x; $n + 1 }
}
my $s = Strict.new;
$s.m(1) for ^N;
throws-like { $s.m('a') }, X::TypeCheck::Assignment, 'the frame reports a failed typed my';
