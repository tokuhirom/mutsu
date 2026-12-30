use Test;

# A subscript or a method on what a conditional, a block or a statement answers
# writes to the container it answers, which gets its Array or Hash when it holds
# nothing yet (#25518).

plan 51;

{
    my $r; (do $r)<b> = 2;
    is-deeply $r, {b => 2}, 'do $r';
    my $s; do { $s }<b> = 2;
    is-deeply $s, {b => 2}, 'do { $s }';
    my @a; (@a[0] if 1)[1] = 2;
    is @a[0][1], 2, 'an element with a statement modifier';
    my %h; (do %h<x>)<y> = 2;
    is-deeply %h, {x => {y => 2}}, 'do %h<x>';
    my %i; (try %i<x>).push(3);
    is-deeply %i, {x => [3]}, 'try %i<x>';
    my $p; (do $p).push(3);
    is-deeply $p, [3], '.push';
    my $q; ($q if 1).append(1, 2);
    is-deeply $q, [1, 2], '.append';
    my $u; (do given 1 { $u })[2] = 3;
    is $u.elems, 3, 'do given';
    my $w; (quietly $w)[1] = 3;
    is $w.elems, 2, 'quietly';
    my $c; (1 ?? $c !! 2)<a><b> = 1;
    is-deeply $c, {a => {b => 1}}, 'a conditional, two levels';
    my %j; (0 ?? 1 !! %j<x>).push(3);
    is-deeply %j, {x => [3]}, 'a conditional over an element';
    my $k; ($k // $k)<a>.push(1);
    is-deeply $k, {a => [1]}, '//';
    my $t; (do $t)<a b> = 1, 2;
    is-deeply $t, {a => 1, b => 2}, 'a slice';
    sub f { (do $r)<c> = 1 }
    f;
    is-deeply $r, {b => 2, c => 1}, 'in a routine';
}

# Other names of the element.
{
    my $r; my $z := (do $r)<a>;
    nok $r.defined, 'a bind creates nothing';
    $z = 4;
    is-deeply $r, {a => 4}, '... until the store';
    my $s; my $y := (1 ?? $s !! 2)<b>; $y = 4;
    is-deeply $s, {b => 4}, 'a bind through a conditional';
    sub rw($x is rw) { $x = 3 }
    my $t; rw((do $t)<a>);
    is-deeply $t, {a => 3}, 'an rw argument';
    my $u; for (do $u)<a> { $_ = 3 }
    is-deeply $u, {a => 3}, 'a loop';
    given my $v { (do $_)<a> = 2 }
    is-deeply $v, {a => 2}, 'the topic';
    given my $w { my $q := do { $_ }; $q.push(1) }
    is-deeply $w, [1], 'a name bound to a block with the topic';
    given my $d = 3 { my $q := (1 ?? $_ !! 5); $q = 4 }
    is $d, 4, '... to a conditional with the topic';
    given my $e { my $q := ($_); $q.push(1) }
    is-deeply $e, [1], '... to the topic in parentheses';
    my @a = 1, 2; for @a { ($_ if 1)++ }
    is-deeply @a, [2, 3], 'the topic of a loop';
    my @b = 1, 2; for @b { rw(do { my $z; $_ }) }
    is-deeply @b, [3, 3], '... as an rw argument';
}

# The operand runs once.
{
    my $n = 0;
    my $r; (do { $n++; $r })<a> += 1;
    is-deeply ($n, $r), (1, {a => 1}), '+=';
    $n = 0; my $s; (do { $n++; $s })<a> //= 1;
    is-deeply ($n, $s), (1, {a => 1}), '//=';
    $n = 0; my $t = [1]; (do { $n++; $t })[0] .= succ;
    is-deeply ($n, $t), (1, [2]), '.=';
    $n = 0; my %h = a => 1; (try { $n++; %h })<a> *= 7;
    is-deeply ($n, %h), (1, {a => 7}), 'try and *=';
    $n = 0; my $u; (do { $n++; $u })<a>.push(1);
    is-deeply ($n, $u), (1, {a => [1]}), '.push';
    my @a = 1, 2; ((do @a)[0] += 5) = 9;
    is-deeply @a, [9, 2], 'what += answers is the element';
}

# Values stay values.
{
    throws-like { (do 5)<a> = 3 }, Exception, 'a number';
    throws-like { (do (1, 2))[0] = 3 }, X::Assignment::RO, 'a list';
    my Int $r;
    throws-like { (do $r)<a> = 3 }, Exception, 'a typed variable';
    my %h;
    nok (1 ?? %h<a> !! {})<b>.defined, 'a read';
    is-deeply %h, {}, '... creates nothing';
}

# A slice that a statement answers holds the containers of the elements.
{
    my @a = 1, 2; my @b := (@a[0, 1]); @b[0]++;
    is-deeply @a, [2, 2], 'a bind of a slice in parentheses';
    my @c = 1, 2; my @d := (1 ?? @c[0, 1] !! 3); @d[0]++;
    is-deeply @c, [2, 2], '... of a conditional';
    my @e = 1, 2; (try @e[0, 1])[0] = 5;
    is-deeply @e, [5, 2], 'try';
    my @f = 1, 2; my $s = (try @f[0, 1]); $s[0] = 5;
    is-deeply @f, [5, 2], '... stored';
    my @g = 1, 2; my @h := do given 1 { @g[0, 1] }; @h[0]++;
    is-deeply @g, [2, 2], 'do given';
}

# A slice through another name of a variable that holds nothing.
{
    my $r; my $q := $r; $q<a b> = 1, 2;
    is-deeply $r, {a => 1, b => 2}, 'a bound name';
    my $s; my $p := $s; $p[0 .. 1] = 1, 2;
    is-deeply $s, [1, 2], '... with a range';
    my $t; my $o := $t; $o<a b> «=» 1;
    is-deeply $t, {a => 1, b => 1}, '... with a hyper';
    sub rw($x is rw) { $x<a b> = 1, 2 }
    my $u; rw($u);
    is-deeply $u, {a => 1, b => 2}, 'an rw parameter';
    sub raw(\x) { x<a b> = 1, 2 }
    my $v; raw($v);
    is-deeply $v, {a => 1, b => 2}, 'a raw parameter';
    my $w; $w[0 .. 1] = 1, 2;
    is-deeply $w, [1, 2], 'the variable itself, with a range';
    my %h; my $k := %h<x>; $k<a b> = 1, 2;
    is-deeply %h, {x => {a => 1, b => 2}}, 'an element';
    my $x; my $y := $x; { $y<a b> = 3, 4 }();
    is-deeply $x, {a => 3, b => 4}, 'in a closure';
    is $y<b>, 4, '... and through the name';
    is-deeply $q, $r, 'both names hold one Hash';
}
