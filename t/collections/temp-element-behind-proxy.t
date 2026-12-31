use v6;
use Test;

# https://github.com/tokuhirom/mutsu/issues/25898
# `temp` and `let` on an element of what a Proxy holds, and Pairs whose value is
# an element of a List.

plan 35;

my $held;
my $p := Proxy.new(FETCH => method () { $held }, STORE => method (\x) { $held = x });
my $alias := $p;

$held = { :a(1) };
{
    temp $p<a> = 4;
    is $held<a>, 4, 'temp on a hash element behind a Proxy sets it';
}
is $held<a>, 1, '... and undoes it';
{
    temp $alias<a> = 4;
    is $held<a>, 4, 'the same through a second name';
}
is $held<a>, 1, '... which is undone';
{
    temp $p<a> = 4;
    {
        temp $p<a> = 5;
        is $held<a>, 5, 'a nested temp sets the element';
    }
    is $held<a>, 4, '... and goes back one step';
}
is $held<a>, 1, '... and to the first value';
{
    temp $p<a>;
    $p<a> = 6;
    is $held<a>, 6, 'temp without a value';
}
is $held<a>, 1, '... is undone';
{ let $p<a> = 4; Nil }
is $held<a>, 1, 'let of a failing block is undone';
{ let $p<a> = 4; 1 }
is $held<a>, 4, '... and of a successful one kept';

$held = [1, 2];
{
    temp $p[0] = 4;
    is-deeply $held, [4, 2], 'temp on an array element behind a Proxy';
}
is-deeply $held, [1, 2], '... is undone';
{
    temp $p[1] += 5;
    is-deeply $held, [1, 7], 'temp with an operator';
}
is-deeply $held, [1, 2], '... is undone';

$held = <a a b>.BagHash;
{
    temp $p<a> = 7;
    is $held<a>, 7, 'temp on a weight behind a Proxy';
}
is $held<a>, 2, '... is undone';
$held = bag <a a b>;
throws-like { temp $p<a> }, Exception, message => /container/, 'a Bag has no containers';

my $value = 1;
my %h;
%h<a> := Proxy.new(FETCH => method () { $value }, STORE => method (\x) { $value = x });
{
    temp %h<a> = 4;
    is $value, 4, 'temp on an element bound to a Proxy stores through it';
}
is $value, 1, '... and back';
my @a;
@a[0] := Proxy.new(FETCH => method () { $value }, STORE => method (\x) { $value = x });
{ let @a[0] = 4; Nil }
is $value, 1, 'let on an array element bound to a Proxy';

my $list = (1, 2);
for (k => $list[0]), :k($list[0]), (k => $list[*-2]), ($list[1] => $list[0]) -> $pair {
    throws-like { $pair.value = 9 }, Exception, "$pair.raku() of a List element is read-only";
}
is-deeply $list, (1, 2), '... and the List keeps its elements';
my $missing = k => $list[5];
try { $missing.value = 9 };
is $list.elems, 2, 'a Pair of an element that is not there does not add it';
is-deeply (k => $list[0, 1]).value, (1, 2), 'a slice as the value';

sub writes(:$k! is raw) { $k = 9 }
throws-like { writes(k => $list[0]) }, Exception, 'a named raw parameter gets the value';
is-deeply $list, (1, 2), '... and the List keeps its elements';

my $x = 1;
my $holds = ($x, 2);
(k => $holds[0]).value = 5;
is $x, 5, 'an element of a List that is a variable is written';
my @array = 1, 2;
(k => @array[0]).value = 5;
is-deeply @array, [5, 2], '... and so is an element of an Array';

my @bound := (1, 2, 3);
throws-like { for @bound[0, 1] { $_ = 9 } }, Exception, 'a loop over a slice of a List cannot write it';
throws-like { for @bound[0, 1] <-> $e { $e = 9 } }, Exception, '... nor with <->';
is-deeply @bound, (1, 2, 3), '... so that it is as it was';
