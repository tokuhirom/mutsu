use Test;

# A sigilless parameter beside named ones binds what it does alone: the
# caller's variable, its array or hash, or a plain value.

sub elem(\h, $i, :$v = 9) { h[$i] = $v; h.elems }
sub set(\h, :$v) { h = $v, $v; h.elems }
sub inc(\n, :$by = 1) { n += $by; n }
sub show(\n, :$x) { n ~ '/' ~ ($x // '-') }
sub cmp-it(\h, $a, :&cmp = &[cmp]) { cmp(h[0], $a) }
sub same(\h, \o, :$n) { h =:= o }
sub what(\h, :$n) { h.VAR.^name }

{
    my @a = 1, 2, 3;
    my %h = a => 1;
    for ^3 {
        is elem(@a, 0, v => $_), 3, 'an element store';
        is @a[0], $_, 'reaches the array';
        is elem(@a, 1), 3, 'with the default';
        is @a[1], 9, 'too';
        is what(@a), 'Array', 'the array itself';
        is what(%h, :1n), 'Hash', 'the hash itself';
        ok same(@a, @a), 'one container';
        ok same(@a, @a, :n), 'and with the name';
        is cmp-it(@a, 5), Less, 'a code default';
        is cmp-it(@a, 5, cmp => -> $, $ { 'mine' }), 'mine', 'or a block';
        is cmp-it(@a, 5, :cmp(&infix:<leg>)), Less, 'or an operator';
    }
    my @alias := @a;
    for 4, 5 {
        is set(@a, v => $_), 2, 'an assignment';
        is-deeply @alias, [$_, $_], 'is one to the array';
    }
}

{
    my $n = 1;
    for ^3 { inc($n); inc($n, by => 10) }
    is $n, 34, 'a scalar variable is written';
    my @e = 1, 2;
    for ^2 { inc(@e[1], :by(5)) }
    is-deeply @e, [1, 12], 'an array element too';
    my %h = k => 1;
    for ^2 { inc(%h<k>, :by(5)) }
    is-deeply %h, %(k => 11), 'and a hash one';
    inc(%h<new>, :by(2));
    is %h<new>, 2, 'a missing one is made';
    for ^2 {
        throws-like { inc(5, :by(1)) }, Exception, 'a value is not';
        sub ro($p) { inc($p, :by(1)) }
        throws-like { ro($n) }, Exception, 'nor a read-only parameter';
        throws-like { inc($n + 1, :by(1)) }, Exception, 'nor a result';
    }
    for 1, 2 { throws-like { inc($_, :by(1)) }, Exception, 'nor the topic of a loop over values' }
    my @l = 1, 2;
    for @l { inc($_, :by(1)) }
    is-deeply @l, [2, 3], 'the topic of a loop over an array is';
    is $n, 34, 'the variable is as it was';
}

{
    is show(1), '1/-', 'a literal';
    is show('a', :x(2)), 'a/2', 'beside a name';
    is show(:x(2), 'b'), 'b/2', 'after it';
    is show(Int.^name, x => 'y'), 'Int/y', 'a call result';
    my $v = 7;
    is show($v, x => $v), '7/7', 'the same variable twice';
    is show((1, 2), :x), '1 2/True', 'a list';
    is show((a => 1), :x), "a\t1/True", 'a pair in parentheses';
    throws-like 'sub q(\n, :$x) { n }; my $v = 1; q($v, :y)', Exception, 'an unknown name';
    throws-like { &show(1, 2, :x) }, Exception, 'one positional too many';
    throws-like { &show(:x) }, Exception, 'one too few';
}

{
    sub typed(Int \n, :$x) { n }
    sub pos(Positional \h, :$x) { h.elems }
    my @a = 1, 2;
    my $s = 'a';
    for ^2 {
        is typed(3, :x), 3, 'a typed term';
        throws-like { typed($s, :x) }, X::TypeCheck::Binding, 'refuses another type';
        throws-like { &typed('a', :x) }, X::TypeCheck::Binding, 'of a value too';
        is pos(@a, :x), 2, 'a Positional one';
    }
}

{
    sub relay(\h, :$v) { elem(h, 0, :$v); set(h, :$v) if $v == 3; h }
    my @a = 1, 2;
    is-deeply relay(@a, :2v), [2, 2], 'a relayed term';
    is-deeply relay(@a, :3v), [3, 3], 'an assignment through it';
    is-deeply @a, [3, 3], 'seen by the caller';
    sub relay-scalar(\n, :$by) { inc(n, :$by) }
    my $n = 1;
    relay-scalar($n, :by(4)) for ^2;
    is $n, 9, 'a relayed scalar';
    sub closure(\h, :$v) { -> { h.push($v); h.elems } }
    my @b;
    my &c = closure(@b, :5v);
    c(); c();
    is-deeply @b, [5, 5], 'a closure over the term';
    sub rec(\h, $n, :$tag = 'x') { return h.elems unless $n; h.push($tag); rec(h, $n - 1, :$tag) }
    my @r;
    is rec(@r, 3, :tag<t>), 3, 'recursion';
    is-deeply @r, [<t t t>.Slip], 'into one array';
    sub in-default(\h, :$n = h.elems) { $n }
    is in-default(@r), 3, 'a default that reads the term';
    is in-default(@r, :1n), 1, 'and one that is given';
    sub in-block(\h, :$n = 2) { (^$n).map({ h[$_] }).join }
    is in-block(@r), 'tt', 'a block that reads the term';
    sub byname(\h, :$n) { EVAL 'h.elems' }
    is byname(@r, :n), 3, 'an EVAL that does';
}

{
    multi ins(\h, $v, :$force!) { h.push($v); 'forced' }
    multi ins(\h, $v) { h[0] = $v; 'plain' }
    multi cnt(\n) { n++; 'one' }
    multi cnt(\n, :$by!) { n += $by; 'by' }
    my @a = 1, 2;
    my $n = 0;
    for ^3 {
        is ins(@a, $_, :force), 'forced', 'a multi with the name';
        is ins(@a, $_), 'plain', 'without it';
        is cnt($n, :by(10)), 'by', 'a scalar with the name';
        is cnt($n), 'one', 'without it';
    }
    is-deeply @a, [2, 2, 0, 1, 2], 'the array has both';
    is $n, 33, 'the scalar too';
}

{
    my Int @t = 1, 2;
    my $h = [1, 2];
    my @s := (1, 2);
    sub list(\h, :$x) { h.^name ~ h.elems }
    for ^2 {
        throws-like { elem(@t, 0, :v<x>) }, X::TypeCheck::Assignment, 'a typed array checks a store';
        is elem(@t, 0, :5v), 2, 'and takes one';
        is list($h, :x), 'Array2', 'a scalar that holds an array';
        is list(@s, :x), 'List2', 'an array variable bound to a list';
        throws-like { elem(@s, 0) }, X::Assignment::RO, 'which takes no store';
        is elem($h, 0, v => $_), 2, 'a store into the held array';
    }
    is $h[0], 1, 'reaches it';
    set($h, :v(6));
    is-deeply $h, (6, 6), 'an assignment replaces what the scalar holds';
    throws-like { set(5, :v(6)) }, Exception, 'a value takes none';
}

done-testing;
