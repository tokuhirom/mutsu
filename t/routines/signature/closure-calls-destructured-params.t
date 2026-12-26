use Test;

# Closures held in variables that take an argument apart.

plan 37;

{
    my &first = -> ($a, $b) { $a };
    my &sum = -> ($a, $b) { $a + $b };
    is (first((1, 2)), first((3, 4)), first(<a b>)).join(','), '1,3,a', 'a list';
    is (sum([1, 2]), sum([3, 4])).join(','), '3,7', 'an array';
    my @p = 5, 6;
    is (sum(@p), sum(@p)).join(','), '11,11', 'an array variable';
    my $p = (7, 8);
    is (sum($p), sum($p)).join(','), '15,15', 'an itemized list';
    my @pairs = (1, 2), (3, 4), (5, 6);
    is @pairs.map({ sum($_) }).join(','), '3,7,11', 'elements';
    my @cells = [1, 2], [3, 4];
    is (sum(@cells[0]), sum(@cells[1])).join(','), '3,7', 'elements of an array';
    is (sum((1, 2).Seq), sum((3, 4).map(* + 1))).join(','), '3,9', 'a Seq';
    is ((try sum((1 .. 2))) // 'died'), 'died', 'a Range, whose Capture has no positionals';
    my &square = -> [$a, $b] { "$a$b" };
    is (square([1, 2]), square((3, 4))).join(','), '12,34', 'brackets';
    my &after = -> $x, ($a, $b) { "$x$a$b" };
    is (after(1, (2, 3)), after('x', ('y', 'z'))).join(','), '123,xyz', 'after a parameter';
    my &between = -> $x, ($a, $b), $y { "$x$a$b$y" };
    is (between(1, (2, 3), 4), between(5, (6, 7), 8)).join(','), '1234,5678', 'between two';
    my &both = -> ($a, $b), ($c, $d) { "$a$b$c$d" };
    is (both((1, 2), (3, 4)), both((5, 6), (7, 8))).join(','), '1234,5678', 'two of them';
}

{
    my &sum = -> ($a, $b) { $a + $b };
    my &tries = -> |c { (try sum(|c)) // 'died' };
    is (tries((1, 2)), tries((1,)), tries((1, 2, 3)), tries((3, 4)), tries(5)).join(','),
        '3,died,died,7,died', 'too few and too many';
    is ((try sum((1, 2), 3)) // 'died'), 'died', 'a surplus argument';
    my &typed = -> (Int $a, Str $b) { "$a$b" };
    is (typed((1, 'x')), typed((2, 'y'))).join(','), '1x,2y', 'typed parts';
    is ((try typed(('x', 1))) // 'died'), 'died', '... which are checked';
    my &filled = -> ($a, $b = 9) { "$a$b" };
    is (filled((1, 2)), filled((1,))).join(','), '12,19', 'a default';
    my &rest = -> ($a, *@r) { "$a|@r[]" };
    is (rest((1, 2, 3)), rest((4,))).join(','), '1|2 3,4|', 'a slurpy';
    my &nested = -> ($a, ($b, $c)) { "$a$b$c" };
    is (nested((1, (2, 3))), nested((4, (5, 6)))).join(','), '123,456', 'a nested one';
    my &named = -> (:$key, :$value) { "$key=$value" };
    is (named((a => 1)), named((b => 2))).join(','), 'a=1,b=2', 'a Pair by its names';
    my &hash = -> (:$x, :$y) { "$x$y" };
    is (hash({ x => 1, y => 2 }), hash({ x => 3, y => 4 })).join(','), '12,34', 'a hash by its keys';
}

{
    my &list = -> ($a, $b) { $a.elems ~ $b };
    is (list(((1, 2), 3)), list(([4, 5, 6], 7))).join(','), '23,37', 'a part that is a list';
    my &each = -> ($a, $b) { my @s; @s.push($_) for $a; @s.elems ~ $b };
    is (each(((1, 2), 3)), each(('x', 7))).join(','), '13,17', '... iterated as one item';
    my &store = -> ($a, $b) { try { $a = 5 }; $a };
    is (store((1, 2)), store((3, 4))).join(','), '1,3', 'a part is readonly';
    my class P { has $.n }
    my &object = -> ($p, $t) { $p.n ~ $t.^name };
    is (object((P.new(n => 1), Int)), object((P.new(n => 2), Str))).join(','), '1Int,2Str',
        'an object and a type';
    my &undefined = -> ($a, $b) { $a.defined ~ $b };
    is (undefined((Any, 1)), undefined((Nil, 2)), undefined((0, 3))).join(','), 'False1,False2,True3',
        'undefined parts';
    my $k = 100;
    my &captured = -> ($a, $b) { my $s = $a * $b; $k += $s; $s + $k };
    is (captured((1, 2)), captured((3, 4))).join(','), '104,126', 'with a variable of its own';
    my &inner = -> ($a, $b) { (1, 2).map({ $_ * $a + $b }).join('/') };
    is (inner((1, 2)), inner((3, 4))).join(','), '3/4,7/10', 'read by an inner block';
    my &swapped = -> ($a, $b) { $a < $b ?? swapped(($b, $a)) !! "$a$b" };
    is (swapped((1, 2)), swapped((4, 3))).join(','), '21,43', 'recursion';
    my @arr = 1, 2;
    my &kept = -> ($a, $b) { @arr[0] = 50; "$a$b" };
    is (kept(@arr), kept(@arr)).join(','), '12,502', 'a part keeps its value';
}

{
    my &made = anon sub (($a, $b)) { $a - $b };
    is (made((5, 2)), made((9, 1))).join(','), '3,8', 'an anonymous sub';
    my &spread = -> $x, ($a, $b) { "$x$a$b" };
    my @args = 1, (2, 3);
    is (spread(|@args), spread(|(4, (5, 6)))).join(','), '123,456', 'arguments from a slip';
}

{
    my &shown = -> ($a, $b) { $a.raku ~ $b };
    is (shown(((1, 2), 3)), shown(([1, 2], 4))).join(','), '$(1, 2)3,$[1, 2]4', 'a list part is an item';
    sub routine(($a, $b)) { $a.raku ~ $b }
    is routine(((1, 2), 3)), '$(1, 2)3', '... in a routine as well';
    sub named-part((:$a)) { $a.raku }
    is named-part({ a => (1, 2) }), '$(1, 2)', '... and by its name';
    is (((1, 2), 3), (4, 5)).map(-> ($a, $b) { $a.raku ~ $b }).join(','), '$(1, 2)3,45', '... and in a map';
    sub raw-part(($a is raw, $b)) { my $n = 0; $n++ for $a; $n }
    is raw-part(((1, 2), 3)), 2, 'a raw part is the list itself';
}
