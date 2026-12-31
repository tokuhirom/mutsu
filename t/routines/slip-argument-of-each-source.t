use Test;

# `f(|EXPR)`: what each kind of source gives the callee (#23853).

plan 22;

sub show(|c) { c.list.map(*.raku).join(' ') ~ (c.hash ?? ' / ' ~ c.hash.sort.map(*.raku).join(' ') !! '') }

my @plain = 1, 2, 3;
is show(|@plain), '1 2 3', 'an array';
is show(|@plain, 4), '1 2 3 4', 'with an argument after it';
is show(0, |@plain), '0 1 2 3', 'and before it';
is show(|@plain, |@plain), '1 2 3 1 2 3', 'twice';
is show(|()), '', 'an empty list';
is show(|(1, 2)), '1 2', 'a list';
my $item = [1, 2];
is show(|$item), '1 2', 'an array in a scalar';
my $itemized = $(1, 2);
is show(|$itemized), '1 2', 'an itemized list';
is show(|@(1, [2, 3])), '1 [2, 3]', 'an inner array stays one argument';
my @bound := (1, 2);
is show(|@bound), '1 2', 'a bound list';
my @lazy = lazy (1..3).map(* + 1);
is show(|@lazy), '2 3 4', 'a lazy array that ends';
is show(|(1..3)), '1 2 3', 'a range';
is show(|(1..3).map(* * 2)), '2 4 6', 'a Seq';
my %h = a => 1;
is show(|%h), ' / :a(1)', 'a hash gives named arguments';
my int @native = 4, 5;
is show(|@native), '4 5', 'a native array';
is show(|5), '5', 'a single value';
my @shaped[2] = 1, 2;
is show(|@shaped), '1 2', 'a shaped array';

sub bump($x is rw, $y) { $x++; $y }
is bump(|@plain[0, 1]), 2, 'a slice to is rw';
is @plain.join(','), '2,2,3', 'which writes the element';
my @two = 1, 2;
bump(|@two);
is @two.join(','), '2,2', 'an array to is rw';
await start { 1 };
is show(|@two), '2 2', 'once a thread has run';
my &f = -> $x { $x };
sub each-time(&g, @p) { (^3).map({ g(|@p) }).join(',') }
is each-time(&f, [7]), '7,7,7', 'to a closure';
