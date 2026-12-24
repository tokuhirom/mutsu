use Test;

# `!`, `not` and the native comparisons answer a Bool wherever their value is
# used, and still count as 0/1 where a native integer is wanted (#23550).
# This file passes under both mutsu and raku.

plan 30;

sub negated($x) { !$x }
is-deeply negated(0), True, '! of a false parameter as the result';
is-deeply negated(1), False, '! of a true parameter as the result';
is-deeply negated('a'), False, '! of a string';
sub negated-return($x) { return !$x }
is-deeply negated-return(0), True, 'return !$x';
sub not-word($x) { not $x }
is-deeply not-word(0), True, 'not $x';
sub twice($x) { !!$x }
is-deeply twice(5), True, '!!$x';
sub typed(Int $x) { !$x }
is-deeply typed(0), True, 'a typed parameter';
sub native-negated(int $x) { !$x }
is-deeply native-negated(0), True, 'a native parameter';

sub less(int $x) { $x < 3 }
is-deeply less(0), True, 'a native int comparison, true';
is-deeply less(5), False, 'a native int comparison, false';
sub more(num $x) { $x > 1e0 }
is-deeply more(0e0), False, 'a native num comparison';
sub grouped(int $x) { ($x == 0) }
is-deeply grouped(0), True, 'a comparison in parentheses';
sub negated-comparison(int $x) { !($x < 3) }
is-deeply negated-comparison(0), False, '! of a comparison';

sub stored($x) { my $y = !$x; $y }
is-deeply stored(1), False, 'through a variable';
sub stored-comparison(int $x) { my $y = $x == 0; $y }
is-deeply stored-comparison(0), True, 'a comparison through a variable';
sub in-string($x) { "a" ~ !$x ~ "{!$x}" }
is in-string(0), 'aTrueTrue', 'in a string';
sub called($x) { (!$x).raku }
is called(0), 'Bool::True', 'as an invocant';
sub in-ternary($x) { $x ?? !$x !! 7 }
is-deeply in-ternary(5), False, 'in one branch of ?? !!';
is-deeply in-ternary(0), 7, 'the other branch of ?? !!';

sub and-value($x) { !$x && 5 }
is-deeply and-value(1), False, '&& answers its false operand';
is-deeply and-value(0), 5, '&& answers its last operand';
sub or-value($x) { !$x || 5 }
is-deeply or-value(0), True, '|| answers its true operand';
sub both(int $x) { $x < 3 && $x > 1 }
is-deeply both(2), True, '&& of two comparisons';
sub int-or(int $x, int $y) { $x || $y }
is-deeply int-or(0, 4), 4, '|| of two native ints is an Int';

sub into-int(int $x) { my int $y = $x < 3; $y }
is-deeply into-int(0), 1, 'into a native int variable';
sub added(int $x) { my int $y = 4; $y + ($x < 3) }
is-deeply added(0), 5, 'as an operand of +';
sub conditions(int $x, $obj) {
    my $r = '';
    $r ~= 'a' if $x < 3 && $x;
    $r ~= 'b' if !$x || $obj;
    $r ~= 'c' unless $x == 1;
    $r
}
is conditions(1, 'o'), 'ab', 'as conditions';
is conditions(0, Any), 'bc', 'as conditions, the other way';

sub nqp-less(int $x) { use nqp; nqp::islt_i($x, 3) }
is-deeply nqp-less(0), 1, 'nqp::islt_i stays an Int';
sub counted($x) { my $i = 0; while !($i == $x) { $i = $i + 1 }; $i }
is counted(3), 3, 'as a loop condition';
