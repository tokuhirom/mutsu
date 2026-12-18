use Test;

# A multi method whose candidates differ by a `where` comparison with an
# `Int` literal runs its winners from call plans held under the `where`
# outcomes that chose them (`vm_method_call_plan_where`). Every call, at one
# call site, must still reach the candidate the full dispatch picks.

plan 7;

class K {
    proto method m(|) {*}
    multi method m(Int $x where * > 0) { "pos $x" }
    multi method m(Int $x where * < -5) { "low $x" }
    multi method m(Int $x)             { "other $x" }
    multi method m(Str $x)             { "str $x" }
}

my $k = K.new;
my @got;
for ^600 -> $i {
    @got.push: $k.m(($i % 9) - 7);
}
is @got[^9].join(','),
    'low -7,low -6,other -5,other -4,other -3,other -2,other -1,other 0,pos 1',
    'each where outcome reaches its own candidate at one site';
is @got.grep(*.starts-with('pos')).elems, 66, 'the positive winner on every turn';
is @got.grep(*.starts-with('low')).elems, 134, 'the second where winner on every turn';

{
    my @s;
    for ^300 -> $i { @s.push: $i %% 2 ?? $k.m($i) !! $k.m("s$i") }
    is @s[^4].join(','), 'other 0,str s1,pos 2,str s3', 'a type change at the site';
}

{
    # A clause the guard cannot answer runs the full dispatch every call.
    class Q {
        multi method m(Int $x where { $_ %% 2 }) { 'even' }
        multi method m(Int $x)                   { 'odd' }
    }
    my $q = Q.new;
    my @q = (^400).map({ $q.m($_) });
    is @q[^4].join(','), 'even,odd,even,odd', 'a block where clause still decides';
}

{
    # A user infix turns the guards off.
    my $n = 0;
    $n += $k.m(3).chars for ^300;
    is $n, 1500, 'before the infix';
    sub infix:<~~~>($a, $b) { $a ~ $b }
    is $k.m(-9), 'low -9', 'with a user infix declared';
}
