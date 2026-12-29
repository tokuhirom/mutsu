use Test;

# `method m($x is raw)` binds its argument's container, or the bare value. The
# checks run several times: the first call of a site and the later ones take
# different paths.

my \ROUNDS = 3;
plan 38 * ROUNDS + 2;

class R {
    has $.a is rw = 1;
    has $!p = 2;
    method set($x is raw, $v = 5) { $x = $v }
    method set1($x is raw) { $x = 5 }
    method inc($x is raw) { $x++ }
    method what($x is raw) { $x.VAR.^name }
    method typed(Int $x is raw) { $x + 1 }
    method typed-set(Int $x is raw) { $x = 9 }
    method any(Mu $x is raw) { $x.^name }
    method push9($x is raw) { $x.push(9); $x[0] = 7 }
    method key($x is raw) { $x<b> = 2; $x<a>++ }
    method count($x is raw) { my $n = 0; $n++ for $x; $n }
    method write($z is rw) { $z = 77 }
    method on($x is raw) { self.write($x) }
    method rec($x is raw, $n) { $n ?? self.rec($x, $n - 1) !! ($x = 'deep') }
    method swap($a is raw, $b is raw) { ($a, $b) = ($b, $a) }
    method keep($x is raw) { return { $x++ } }
    method ret($x is raw) is rw { $x }
    method block($x is raw) { { $x = 8 }(); $x }
    method mixed($x is raw) { try { $x = 1 }; $x }
    method beside($a, $x is raw, :$k = 3) { $x = $a + $k }
    method own { self.set1($!p); $!p }
    method plain($x) { self.set1($x) }
    method after($x) { my $y = 1; self.set1($y); $y + $x }
}

sub ro($what, &code) {
    throws-like &code, Exception, "$what is read-only", message => /immutable|readonly|'concrete object'|mutable|'writable container'/;
}

sub checks {
    my $o = R.new;
    my $v = 1;
    $o.set1($v);
    is $v, 5, 'a variable is assigned through the parameter';
    $o.inc($v);
    is $v, 6, 'and stepped';
    is $o.what($v), 'Scalar', 'the parameter is its container';
    is $o.what(3), 'Int', 'a literal has no container';
    my @a = 1, 2, 3;
    my %h = a => 1;
    $o.set1(@a[1]);
    $o.set1(%h<z>);
    is-deeply @a, [1, 5, 3], 'an array element';
    is-deeply %h, {a => 1, z => 5}, 'a missing hash element is created';
    ro 'a literal', { $o.set1(3) };
    ro 'an increment of a literal', { $o.inc(1) };
    ro 'a plain parameter', { $o.plain($v) };
    is $v, 6, 'the variable keeps its value';
    ro 'an array', { $o.set1(@a) };
    is $o.what(@a), 'Array', 'an array binds itself';
    $o.push9(@a);
    is-deeply @a, [7, 5, 3, 9], 'elements are stored into the array';
    $o.key(%h);
    is-deeply %h, {a => 2, b => 2, z => 5}, 'and into the hash';
    is $o.count(@a), 4, 'an array iterates its elements';
    my $s = [1, 2, 3];
    is $o.count($s), 1, 'one in a scalar is one item';
    my @l = 1, 2, 3;
    $o.inc($_) for @l;
    is-deeply @l, [2, 3, 4], 'the topic of a loop over an array';
    ro 'the topic over values', { for 1, 2 { $o.set1($_) } };

    $o.on($v);
    is $v, 77, 'passed on to an `is rw` parameter';
    $o.rec($v, 3);
    is $v, 'deep', 'passed on through a recursion with the same name';
    is $o.after(1), 6, 'a read-only parameter of the same name in the caller';
    my ($p, $q) = 1, 2;
    $o.swap($p, $q);
    is "$p $q", '2 1', 'two of them';
    my $n = 5;
    my $c = $o.keep($n);
    $c() for ^2;
    is $n, 7, 'a closure keeps the container';
    $o.ret($n) = 100;
    is $n, 100, 'an `is rw` method returns it';
    is $o.block($n), 8, 'written in an inner block';

    my $t = 4;
    is $o.typed($t), 5, 'a typed parameter';
    is $o.typed(6), 7, 'a typed parameter given a value';
    throws-like { $o.typed("a") }, X::TypeCheck::Binding::Parameter, 'a wrong type';
    my $str = "a";
    throws-like { $o.typed($str) }, X::TypeCheck::Binding::Parameter, 'a wrong type in a variable';
    my Int $i = 3;
    throws-like { $o.set($i, "s") }, X::TypeCheck::Assignment, "the variable's own type is checked";
    is $i, 3, 'and it keeps its value';
    $o.typed-set($i);
    is $i, 9, 'assigned through a typed parameter';
    is $o.any(Mu) ~ $o.any(3) ~ $o.any($i), 'MuIntInt', 'a parameter of type Mu';

    $o.set1($o.a);
    is $o.a, 5, 'an `is rw` accessor';
    is $o.own, 5, 'a private attribute';
    my $k;
    $o.beside(1, $k);
    is $k, 4, 'beside other parameters';
    $o.beside(1, $k, :k(8));
    is $k, 9, 'with a named argument';
    is ($o.mixed(5), $o.mixed($k), $o.mixed(6), $k).join(' '), '5 1 6 1', 'values and variables in turn';
}
checks() for ^ROUNDS;

{
    my $o = R.new;
    my $w = 0;
    $o.inc($w) for ^30;
    is $w, 30, 'called from one site many times';
    my $stored = 0;
    my $proxy := Proxy.new(FETCH => { $stored }, STORE => -> $, $n { $stored = $n * 2 });
    $o.set1($proxy) for ^3;
    is $stored, 10, 'a Proxy is stored through';
}
