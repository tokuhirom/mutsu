use Test;
use nqp;

# #20034: an assignment to a topic that holds a Scalar stores the value in
# that Scalar, so a list is itemized there, as it is in `my $x = (1, 2)`. A
# topic bound to a list (`given`, `for`) holds the list itself. Expectations
# are rakudo 2026.11's.

plan 11;

$_ = (1, 2);
is $_.raku, '$(1, 2)', 'an assigned list is itemized';
is-deeply ($_,).raku, '($(1, 2),)', '... as one item of a list';
my @b = $_;
is @b.elems, 1, '... and does not flatten into an array';
{
    my $o := IterationBuffer.new;
    nqp::push($o, $_);
    is $o.List.raku, '($(1, 2),)', '... nor into a pushed buffer';
}

$_ = [1, 2];
is $_.raku, '$[1, 2]', 'an assigned Array';
$_ = { a => 1 };
is $_.raku, '${:a(1)}', 'an assigned Hash';
$_ = 5;
is $_.raku, '5', 'an assigned Int';

given (3, 4) {
    is $_.raku, '(3, 4)', 'a topic bound by given holds the list itself';
}
for (7, 8), (9, 10) {
    is $_.raku, ($_[0] == 7 ?? '(7, 8)' !! '(9, 10)'), "a loop's topic is each list";
}
sub in-a-routine { $_ = (1, 2); $_.raku }
is in-a-routine(), '$(1, 2)', "a routine's topic";
