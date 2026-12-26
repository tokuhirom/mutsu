use Test;

# `{ $_ => $k }` holds the container of `$k`, whichever way the block is called.

plan 35;

{
    my $k = 2;
    my &f = -> $a { $a => $k };
    my $p = f(1);
    is-deeply $p, (1 => 2), 'a pair of a parameter and a captured variable';
    $p.value = 9;
    is $k, 9, 'a store through the pair reaches the variable';
    $k = 4;
    is $p.value, 4, 'the pair sees a store into the variable';
    is-deeply (1, 2).map(-> $a { $a => $k }).List, (1 => 4, 2 => 4), 'map';
    is-deeply (1, 2).map({ $_ => $k }).List, (1 => 4, 2 => 4), 'map over the topic';
    my @m = (1, 2).map(-> $a { $a => $k });
    @m[0].value = 7;
    is-deeply @m, [1 => 7, 2 => 7], 'mapped pairs share the variable';
    is $k, 7, '... and reach it';
    is-deeply (1, 2).map(-> $a { $a => $k }).hash, { 1 => 7, 2 => 7 }, 'a hash of them';
    is-deeply (1, 2).grep(-> $a { ($a => $k).value > 1 }).List, (1, 2), 'grep';
    is-deeply (-> $a { $a => ($a => $k) })(1), (1 => (1 => 7)), 'nested';
    is-deeply (-> $a { $a => $a + $k })(1), (1 => 8), 'a computed value';
    is-deeply (-> $a { $a => ($a ?? $k !! 0) })(1), (1 => 7), 'a chosen value';
    is-deeply (-> $a { ($a => $k, 'b' => $k) })(1), (1 => 7, b => 7), 'a list of pairs';
    is-deeply (-> $a { ($a, 1) => 2 })(1), ((1, 1) => 2), 'a list as the key';
    is-deeply (* => $k)(1), (1 => 7), 'a WhateverCode';
    my $kp = (-> $a { $k => $a })(1);
    $k = 77;
    is-deeply $kp, (7 => 1), 'the key is a value';
}
{
    my Int $t = 3;
    my $q = (-> $a { $a => $t })(1);
    is-deeply $q, (1 => 3), 'a typed variable';
    dies-ok { $q.value = "x" }, '... checks a store through the pair';
    is $t, 3, '... which leaves it alone';
    my $u;
    my $r = (-> $a { $a => $u })(1);
    $r.value = 3;
    is $u, 3, 'an undefined variable takes a store';
    $r.value = Nil;
    is-deeply $u, Any, '... and Nil resets it';
    my $h = {};
    my @l = 1, 2;
    (-> $a { $a => $h })(1).value<x> = 1;
    is-deeply $h, { x => 1 }, 'a hash in a scalar';
    my $l = (-> $a { $a => @l })(1);
    @l.push(3);
    is-deeply $l.value, [1, 2, 3], 'an array';
}
{
    my $v = 5;
    dies-ok { (-> $a { x => $a })(3).value = 1 }, 'a read-only parameter stays read-only';
    dies-ok { (-> $a { x => $a })($v).value = 1 }, '... for a variable too';
    is $v, 5, '... which keeps its value';
    my $s = (-> $a { my $own = $a; x => $own })(1);
    $s.value = 8;
    is-deeply $s, (x => 8), 'a variable of the block';
    is-deeply (-> $a is copy { $a++; x => $a })(1), (x => 2), 'is copy';
    (-> $a is rw { x => $a })($v).value = 6;
    is $v, 6, 'is rw';
    is-deeply (1, 2).map(-> $a { my $own = $a; x => $own }).List, (x => 1, x => 2),
        'each call has a variable of its own';
}
{
    my class D { method defined { False } }
    my $d = D.new;
    is-deeply (1, Int, "").map(-> $a { defined $a }).List, (True, False, True), 'defined';
    is-deeply (-> $a { defined $a })($d), defined($d), 'defined of an object';
    is-deeply (1, Any).grep({ defined $_ }).List, (1,), 'defined of the topic';
}
{
    my sub defined($x) { 'mine' }
    is (-> $a { defined $a })(1), 'mine', 'a sub of the same name';
    is (-> $a { defined($a) ~ '!' })(1), 'mine!', '... in an expression';
}
