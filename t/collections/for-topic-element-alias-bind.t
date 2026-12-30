# A `for @a { ... }` loop binds `$_` to each element's own container. The loop
# has a short way of doing it for ordinary elements and a general one for the
# rest; both have to agree, also when one loop takes both.
use Test;

sub add-one($x is rw) { $x++ }
sub raw-set(\x) { x = 9 }
class C { method bump($x is rw) { $x += 10 }; method twice($x) { $x * 2 } }
my $o = C.new;

{
    my @a = 1, 2, 3;
    my $s = 0;
    for @a { $s += $o.twice($_) }
    is $s, 12, 'a topic passed to a method';
    is-deeply @a, [1, 2, 3], '... which leaves the array alone';
    for @a { $o.bump($_) }
    is-deeply @a, [11, 12, 13], 'an is rw parameter writes the element';
    for @a { add-one($_) }
    is-deeply @a, [12, 13, 14], '... of a sub too';
    for @a { raw-set($_) }
    is-deeply @a, [9, 9, 9], '... and a sigilless one';
    for @a { $_ = $o.twice($_) }
    is-deeply @a, [18, 18, 18], 'an assignment to the topic writes the element';
    for @a { $_++; $o.twice($_) }
    is-deeply @a, [19, 19, 19], '... and an increment';
}
{
    my @a = 1, 2, 3;
    my @seen;
    for @a { @seen.push: $o.twice($_); @a[1] = 20 if $_ == 1 }
    is-deeply @seen, [2, 40, 6], 'a later element changed by the body';
    @seen = ();
    for @a { my $was = $o.twice($_); @a[0] = 7 if $++ == 0; @seen.push: $_ }
    is-deeply @seen, [7, 20, 3], 'the running element changed by the body';
    @seen = ();
    for @a { @seen.push: $o.twice($_); @a.push(5) if @a < 5 }
    is-deeply @seen, [14, 40, 6, 10, 10], 'elements pushed while the loop runs';
    @seen = ();
    for @a { @seen.push: $o.twice($_); @a = 1, 1, 1 }
    is-deeply @seen, [14, 40, 6, 10, 10], 'an array assigned while the loop runs';
}
{
    my @a = 1, 2, 3;
    my @code;
    for @a { @code.push: { $o.twice($_) } }
    is-deeply @code.map({ $_() }).List, (2, 4, 6), 'closures keep the topic of their iteration';
    @a[0] = 50;
    is @code[0](), 100, '... which is the element';
}
{
    my @a = 1, Int, 3, Str, 5;
    my @seen;
    for @a { @seen.push: .defined ?? $o.twice($_) !! .^name }
    is-deeply @seen, [2, 'Int', 6, 'Str', 10], 'type objects among the elements';
    for @a { $_ = 0 without $_ }
    is-deeply @a, [1, 0, 3, 0, 5], '... are elements to write to';
    my @h = 1, 2, 3;
    @h[5] = 6;
    @seen = ();
    for @h { @seen.push: .defined ?? $o.twice($_) !! 'hole' }
    is-deeply @seen, [2, 4, 6, 'hole', 'hole', 12], 'holes';
    @h[1]:delete;
    for @h { $_ //= 1 }
    is-deeply @h, [1, 1, 3, 1, 1, 6], '... filled through the topic';
}
{
    my $store;
    my @a = 1, 2, 3;
    @a[1] := Proxy.new(FETCH => { 7 }, STORE => -> $, $v { $store = $v });
    my @seen;
    for @a { @seen.push: $o.twice($_); $_ = 4 }
    is-deeply @seen, [2, 14, 6], 'a Proxy among the elements';
    is $store, 4, '... stores through its STORE';
    is-deeply (@a[0], @a[2]), (4, 4), '... and its neighbours as elements do';
}
{
    my $v = 5;
    my @a = 1, 2;
    @a[1] := $v;
    for @a { $o.bump($_) }
    is $v, 15, 'an element bound to a variable';
    @a[0] := 3;
    my @seen;
    for @a { @seen.push: $o.twice($_) }
    is-deeply @seen, [6, 30], 'an element bound to a value';
    dies-ok { for @a { $_ = 1 } }, '... cannot be assigned';
}
{
    my Int @a = 1, 2;
    throws-like { for @a { $o.twice($_); $_ = 'x' } }, X::TypeCheck::Assignment,
        'a typed element checks what the topic stores', symbol => /'@a'/;
    my int @n = 1, 2, 3;
    for @n { $_ = $o.twice($_) }
    is @n.join(','), '2,4,6', 'native elements';
}
{
    my @a = 1, 2;
    my @b = 10, 20;
    my @seen;
    for @a { for @b { @seen.push: $o.twice($_) }; @seen.push: $_; $_++ }
    is-deeply @seen, [20, 40, 1, 20, 40, 2], 'nested loops';
    is-deeply @a, [2, 3], '... write their own element';
    given 'outer' {
        for @a { $o.twice($_) }
        is $_, 'outer', 'the topic around the loop is back after it';
    }
    @seen = ();
    for @a { next if $_ == 2; @seen.push: $o.twice($_); last }
    is-deeply @seen, [6], 'next and last';
    my $again = 0;
    for @a { $_ += 1; redo if $again++ == 0 }
    is-deeply @a, [4, 4], 'redo keeps the element';
}
{
    my @a = <ab bc>;
    for @a { $o.can($_); s/b/X/ }
    is-deeply @a, ['aX', 'Xc'], 'a substitution on the topic';
    for @a { $o.can($_); .=lc }
    is-deeply @a, ['ax', 'xc'], '... and a .= call';
    my @r = [1, 2], [3];
    for @r { .push(0) }
    is-deeply @r, [[1, 2, 0], [3, 0]], 'arrays in the array';
    sub walk(@l) { my $n = 0; for @l { $n += $_ ~~ Array ?? walk($_) !! 1 }; $n }
    is walk([1, [2, [3, 4]], 5]), 5, 'a loop that calls itself';
    my @l = lazy 1, 2, 3;
    my $s = 0;
    for @l { $s += $o.twice($_); last if $_ == 3 }
    is $s, 12, 'a lazy array';
}
done-testing;
