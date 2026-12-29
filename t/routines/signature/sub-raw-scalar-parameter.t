use Test;

# `sub f($x is raw)` binds its argument's container, or the bare value.

plan 58;

sub set($x is raw, $v = 5) { $x = $v }
sub set1($x is raw) { $x = 5 }
sub inc($x is raw) { $x++ }
sub what($x is raw) { $x.VAR.^name }
sub typed(Int $x is raw) { $x + 1 }
sub ro($what, &code) {
    throws-like &code, Exception, "$what is read-only", message => /immutable|readonly|'concrete object'|mutable|'writable container'/;
}

{
    my $v = 1;
    set1($v);
    is $v, 5, 'a variable is assigned through the parameter';
    inc($v);
    is $v, 6, 'and stepped';
    is what($v), 'Scalar', 'the parameter is its container';
    set1(my $new);
    is $new, 5, 'a variable declared in the argument';
    my $undef;
    set1($undef);
    is $undef, 5, 'an undefined variable';
}

{
    my @a = 1, 2, 3;
    my %h;
    set1(@a[1]);
    is-deeply @a, [1, 5, 3], 'an array element';
    set1(%h<z>);
    is-deeply %h, {z => 5}, 'a missing hash element is created';
    set1(@a[4]);
    is @a[4], 5, 'an element past the end';
    is what(@a[0]), 'Scalar', 'an element is a container';
}

ro 'a literal', { set1(3) };
ro 'a computed value', { set1(3 + 1) };
ro 'a type object', { set1(Int) };
ro 'an increment of a literal', { inc(1) };
is what(3), 'Int', 'a literal has no container';

{
    my \t = 3;
    my $b := 7;
    constant C = 4;
    ro 'a sigilless term', { set1(t) };
    ro 'a variable bound to a value', { set1($b) };
    ro 'a constant', { set1(C) };
    sub via($p) { set1($p) }
    ro 'a plain parameter', { via(1) };
    my $v = 1;
    ro 'a plain parameter bound to a variable', { via($v) };
    is $v, 1, 'the variable keeps its value';
}

{
    my @a = 1, 2;
    my %h = a => 1;
    is what(@a), 'Array', 'an array binds itself';
    is what(%h), 'Hash', 'a hash binds itself';
    ro 'an array', { set1(@a) };
    ro 'a hash', { set1(%h) };
    is-deeply @a, [1, 2], 'the array is unchanged';
    sub push9($x is raw) { $x.push(9); $x[0] = 7 }
    push9(@a);
    is-deeply @a, [7, 2, 9], 'elements are stored into the array';
    sub key($x is raw) { $x<b> = 2; $x<a>++ }
    key(%h);
    is-deeply %h, {a => 2, b => 2}, 'and into the hash';
    my $r = [1, 2];
    push9($r);
    is-deeply $r, [7, 2, 9], 'an array in a scalar';
    set1($r);
    is $r, 5, 'which can be replaced';
    sub count($x is raw) { my $n = 0; $n++ for $x; $n }
    is count(@a), 3, 'an array iterates its elements';
    my $s = [1, 2, 3];
    is count($s), 1, 'one in a scalar is one item';
}

{
    my @a = 1, 2, 3;
    inc($_) for @a;
    is-deeply @a, [2, 3, 4], 'the topic of a loop over an array';
    for @a -> $e is rw { inc($e) }
    is-deeply @a, [3, 4, 5], 'an `is rw` loop variable';
    ro 'the topic over values', { for 1, 2 { set1($_) } };
    $_ = 10;
    set1($_);
    is $_, 5, 'the topic itself';
}

{
    sub inner($z is rw) { $z = 77 }
    sub outer($x is raw) { inner($x) }
    my $v = 1;
    outer($v);
    is $v, 77, 'passed on to an `is rw` parameter';
    ro 'a value passed on to `is rw`', { outer(1) };
    sub rec($x is raw, $n) { $n ?? rec($x, $n - 1) !! ($x = 'deep') }
    rec($v, 3);
    is $v, 'deep', 'passed on through a recursion with the same name';
    sub same-name($x) { my $y = 1; set1($y); $y + $x }
    is same-name(1), 6, 'a read-only parameter of the same name in the caller';
    sub shadow($x is raw) { what-value(3); $x = 8 }
    sub what-value($x is raw) { $x }
    shadow($v);
    is $v, 8, 'a read-only call of the same name does not stick';
}

{
    sub rebind($x is raw) { my $y := $x; $y = 9; $x }
    my $v = 1;
    is rebind($v), 9, 'bound on to another name';
    is $v, 9, 'which writes the same variable';
    sub swap($a is raw, $b is raw) { ($a, $b) = ($b, $a) }
    my $p = 1;
    my $q = 2;
    swap($p, $q);
    is "$p $q", '2 1', 'two of them';
    sub keep($x is raw) { return { $x++ } }
    my $n = 5;
    my $c = keep($n);
    $c();
    $c();
    is $n, 7, 'a closure keeps the container';
    sub rwret($x is raw) is rw { $x }
    rwret($n) = 100;
    is $n, 100, 'an `is rw` routine returns it';
    sub block($x is raw) { { $x = 8 }(); $x }
    is block($n), 8, 'written in an inner block';
}

{
    my $v = 4;
    is typed($v), 5, 'a typed parameter';
    is typed(6), 7, 'a typed parameter given a value';
    throws-like { typed("a".self) }, X::TypeCheck::Binding::Parameter, 'a wrong type';
    my Int $i = 3;
    throws-like { set($i, "s") }, X::TypeCheck::Assignment, "the variable's own type is checked";
    is $i, 3, 'and it keeps its value';
    my $str = "a";
    throws-like { typed($str) }, X::TypeCheck::Binding::Parameter, 'a wrong type in a variable';
}

{
    class K { has $.a is rw = 1; has $!p = 2; method z { set1($!p); $!p } }
    my $o = K.new;
    set1($o.a);
    is $o.a, 5, 'an `is rw` accessor';
    is K.new.z, 5, 'a private attribute';
}

{
    my $captured = 1;
    my &c = { set1($captured) };
    c();
    is $captured, 5, 'a variable captured by a closure';
    my @got;
    my $w = 0;
    for ^30 { inc($w); @got.push(what($w)) if $_ == 29 }
    is $w, 30, 'called from one site many times';
    is-deeply @got, ['Scalar'], 'and still a container';
    sub mixed($x is raw) { try { $x = 1 }; $x }
    is (mixed(5), mixed($w), mixed(6), $w).join(' '), '5 1 6 1', 'values and variables in turn';
}
