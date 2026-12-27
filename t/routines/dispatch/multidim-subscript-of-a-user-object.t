use Test;

# `$o[1;0]` and `$o{"a";"b"}` of an object with its own AT-POS, AT-KEY,
# ASSIGN-POS or ASSIGN-KEY (#25189).

plan 24;

class Rows {
    has @.asked;
    method AT-POS($i) { @!asked.push($i); [10 + $i, 20 + $i, 30 + $i] }
    method elems { 2 }
}

{
    my $o = Rows.new;
    is-deeply $o[1;*-1], (31,), 'the last element of a row';
    is-deeply $o.asked, [1], 'the row is asked for once';
    is-deeply $o[^2;0], (10, 11), 'a slice of rows';
    is-deeply $o[(0, 1);1], (20, 21), 'a list of rows';
}

{
    class Handled { has @.a handles <AT-POS elems> }
    my $o = Handled.new(a => [[1, 2], [3, 4]]);
    is-deeply $o[*;0], (1, 3), 'every row of a delegated AT-POS';
    is $o[1;1], 4, 'one element after the slice';
}

{
    class Keys { method AT-KEY($k) { %(b => $k ~ "-b", c => $k ~ "-c") }; method keys { <x y> } }
    my $o = Keys.new;
    is-deeply $o{"a";"b"}, ("a-b",), 'AT-KEY for the first key';
    is-deeply $o{"a";<b c>}, ("a-b", "a-c"), 'a slice of the second key';
}

{
    class Dies { method AT-POS(*@i) { die "no @i[]" } }
    throws-like { Dies.new[3;0].sink }, X::AdHoc, message => "no 3 0", 'an error of AT-POS is thrown';
}

{
    my @stored;
    class Stores { method ASSIGN-POS(*@a) { @stored = @a; @a[*-1] } }
    my $o = Stores.new;
    $o[0;1] = 5;
    is-deeply @stored, [0, 1, 5], 'ASSIGN-POS gets every index';
}

# A row that something is bound to, a range, an object or a Seq as a row.
{
    my @a = [1, 2], [3, 4];
    my $r := @a[1];
    is @a.AT-POS(1, 1), 4, 'AT-POS in a bound row';
    ok @a.EXISTS-POS(1, 1), 'EXISTS-POS in a bound row';
    nok @a.EXISTS-POS(1, 5), 'EXISTS-POS past the end of a bound row';
    @a.ASSIGN-POS(1, 1, 9);
    is $r[1], 9, 'ASSIGN-POS in a bound row';
}
{
    my @a = 1..3, "a".."c";
    is @a.AT-POS(1, 1), "b", 'AT-POS in a range';
    ok @a.EXISTS-POS(0, 2), 'EXISTS-POS in a range';
    nok @a.EXISTS-POS(0, 3), 'EXISTS-POS past the end of a range';
    my @s = (1, 2, 3).map(* + 1), ;
    is @s.AT-POS(0, 1), 3, 'AT-POS in a Seq';
}
{
    class Own { method AT-POS($i) { "e$i" }; method EXISTS-POS($i) { $i == 1 } }
    my @a = Own.new, 2;
    is @a.AT-POS(0, 1), "e1", 'the AT-POS of a row';
    ok @a.EXISTS-POS(0, 1), 'the EXISTS-POS of a row';
    nok @a.EXISTS-POS(0, 2), 'its answer for another index';
}
{
    my @a = [1, [2, 3]], ;
    my $r := @a[0][1];
    is @a.AT-POS(0, 1, 1), 3, 'a bound row two levels down';
    ok @a.EXISTS-POS(0, 1, 1), 'and whether it exists';
}
{
    my @a = [1, 2], ;
    is @a.AT-POS(0, 0), 1, 'a row that nothing is bound to';
}
