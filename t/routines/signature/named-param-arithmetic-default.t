# An omitted named parameter whose default is arithmetic on constants and
# variables of the file: computed before a compiled body starts (ADR-23196 C3).
use Test;

plan 20;

my $eps = 0.25;
sub near($x, :tol(:$tolerance) = 2 * $eps) { $x.abs <= $tolerance }
sub scaled($x, :$by = $eps * 4 + 1) { $x * $by }
sub negated($x, :$by = -$eps) { $x * $by }

my $hits = 0;
for ^400 { $hits++ if near(0.5); $hits++ if near(0.75) }
is $hits, 400, 'the default of a renamed parameter';
is near(3, :tol(4)), True, 'the argument wins over the default';

my $sum = 0;
$sum += scaled(3) for ^400;
is $sum, 2400, 'two operators';
$sum = 0;
$sum += negated(4) for ^400;
is $sum, -400, 'a negated variable';

$eps = 1;
is near(2), True, 'the default reads the variable on every call';
is scaled(3), 15, 'so does the other one';

{
    my $eps = 100;
    is near(3), False, 'a variable of the caller with the same name is not read';
}

$eps = '3';
is near(6), True, 'a string operand';
is scaled(1), 13, 'a string operand of a longer default';
$eps = 1;

sub earlier($x, :$eps = 5, :$twice = 2 * $eps) { $x + $twice }
$sum = 0;
$sum += earlier(1) for ^400;
is $sum, 4400, 'an earlier parameter named like a variable of the file';
is earlier(1, :eps(7)), 15, 'its argument';

my $zero = 0;
sub ratio($x, :$r = 1 / $zero) { $x }
$sum = 0;
$sum += ratio(1) for ^400;
is $sum, 400, 'a division by zero that nobody reads';

sub typed($x, Int :$n = 2 * $eps) { $x + $n }
$sum = 0;
$sum += typed(1) for ^400;
is $sum, 1200, 'a typed parameter';
$eps = 0.5e0;
dies-ok { typed(1) }, 'a default of another type is refused';

module Limits {
    our $limit is export = 3;
    my $half = 0.5;
    sub within($x, :$max = $limit * $half) is export { $x <= $max }
    sub own($x, :$limit = 4, :$max = $limit * 2) is export { $x + $max }
    sub set-limit($n) is export { $limit = $n }
}
import Limits;
$hits = 0;
for ^400 { $hits++ if within(1.5); $hits++ if within(1.6) }
is $hits, 400, 'variables of the package';
set-limit(10);
is within(5), True, 'an `our` variable changed by its package';
$Limits::limit = 1;
is within(5), False, 'and from outside';
$sum = 0;
$sum += own(1) for ^400;
is $sum, 3600, 'a parameter named like an `our` variable';
is own(1, :limit(5)), 11, 'its argument';

{
    my $eps = 10;
    sub inner($x, :$m = $eps * 2) { $x + $m }
    my $s = 0;
    $s += inner(1) for ^400;
    is $s, 8400, 'a sub of a block reads the variable of the block';
}
