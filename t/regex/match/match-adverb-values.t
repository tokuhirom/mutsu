use Test;

# https://github.com/tokuhirom/mutsu/issues/23678

plan 25;

# A match with :g, :ov or :x assigned to a scalar is the list of matches.
{
    my $m = "ab c" ~~ m:g/\w/;
    is $m.elems, 3, 'my $m = … ~~ m:g holds every match';
    is $m[1].Str, 'b', '… which can be subscripted';
    is +$m, 3, '… and counted';
    is $m.^name, 'List', '… and is a List';
    my $count = 0;
    $count++ for $m;
    is $count, 1, '… held as one item';

    $m = "abc" ~~ m:ov/./;
    is $m.join('-'), 'a-b-c', 'a plain assignment of m:ov keeps the list';
    $m = "abc" ~~ m:2x/./;
    is $m.join('-'), 'a-b', '… and of m:2x';
    $m = "abc" ~~ m:g/z/;
    is $m.elems, 0, 'no match is an empty list';
    nok $m, '… which is false';
    state $s = "abc" ~~ m:g/./;
    is $s.elems, 3, 'a state variable keeps the list';
    my $n = "ab" !~~ m:g/\w/;
    is-deeply $n, False, '!~~ gives a Bool';
    my $plus = +("abc" ~~ m:g/./);
    is $plus, 3, 'the count is still there when asked for';
}

# :x and :nth read a value out of the variable that holds it.
{
    my $x = 1..2;
    is "abcabc".match(/a|b/, :$x).elems, 2, '.match with a Range in :$x';
    is "abcabc".match(/a|b/, :x($x)).elems, 2, '… and in :x($x)';
    is "abcabc".subst(/a|b/, 'X', :$x), 'XXcabc', '.subst with a Range in :$x';
    $x = 5..6;
    is "abcabc".subst(/a|b/, 'X', :$x), 'abcabc', '… that asks for too many matches';
}
sub x-of($x) { ("abc" ~~ m:x($x)/\w/).join('-') }
is x-of(1..2), 'a-b', 'm:x with a Range parameter';
is x-of(2..*), 'a-b-c', '… without an end';

sub nth-of($n) { ("abc" ~~ m:nth($n)/\w/).join('-') }
is nth-of(2..3), 'b-c', 'm:nth with a Range parameter';
is nth-of((1, 3)), 'a-c', '… with a List';
is nth-of([1, 3]), 'a-c', '… with an Array';

sub subst-nth($n) { "abc".subst(/\w/, 'X', :nth($n)) }
is subst-nth(2..3), 'aXX', '.subst with :nth and a Range parameter';
is subst-nth((1, 3)), 'XbX', '… and a List';

sub s-nth($n) { my $s = "abc"; $s ~~ s:nth($n)/\w/X/; $s }
is s-nth(2..3), 'aXX', 's:nth with a Range parameter';
is s-nth((1, 3)), 'XbX', '… and a List';
