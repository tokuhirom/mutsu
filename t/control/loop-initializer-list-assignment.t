use Test;

# A list assignment in the initializer of a C-style loop takes the whole list.

plan 15;

loop (my @s = [1, 0], [1]; ;) { is-deeply @s, [[1, 0], [1]], 'my @s = two arrays'; last }
loop (my @n = 1, 2; ;) { is-deeply @n, [1, 2], 'my @n = two numbers'; last }
loop (my %h = a => 1, b => 2; ;) { is-deeply %h, {:1a, :2b}, 'my %h = two pairs'; last }
loop (state @t = 1, 2; ;) { is-deeply @t, [1, 2], 'state @t'; last }
loop (my Int @i = 1, 2; ;) { is-deeply @i.List, (1, 2), 'my Int @i'; last }
loop (my @z = 1, 2 Z 3, 4; ;) { is-deeply @z, [(1, 3), (2, 4)], 'a list infix'; last }
loop (my @m = map { $_ + 1 }, 1, 2; ;) { is-deeply @m, [2, 3], 'a list operator'; last }
loop (my @d = do { 1, 2 }; ;) { is-deeply @d, [1, 2], 'one list'; last }
loop (my @e = [1, 0], [1], ; ;) { is-deeply @e, [[1, 0], [1]], 'a comma at the end'; last }

{
    my $seen = '';
    loop (my @q = <a b c>; @q; ) { $seen ~= @q.shift }
    is $seen, 'abc', 'the array is one that can be shifted';
}
{
    my $seen = '';
    loop (my @l = 1, 2, 3; @l > 1; @l.pop) { $seen ~= @l.elems }
    is $seen, '32', 'the condition and the step see it';
}
{
    my @seen;
    loop (my $i = 0, my $j = 3; $i < $j; $i++, $j--) { @seen.push: "$i$j" }
    is-deeply @seen, ['03', '12'], 'declarations of scalars are still separate';
}
{
    my @seen;
    loop (my $i = 0, my @l = 5, 6; $i < @l; $i++) { @seen.push: @l[$i] }
    is-deeply @seen, [5, 6], 'an array behind a scalar takes the rest';
}
loop (my @a = 1, 2, my $b = 3; ;) {
    is-deeply @a, [1, 2, 3], 'a declaration inside the list is a part of it';
    is $b, 3, '... and declares its variable';
    last;
}
