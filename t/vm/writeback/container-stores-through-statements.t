use v6;
use Test;

# Stores through what a block, a statement or a routine answers, and through a
# `:=` in a closure (follow-up of #25518 and #25641).

plan 26;

# In the body of a `.map` block, a statement in front of `.push` or a
# subscript hands on its variable.
{
    my Array $r;
    (^2).map({ ($r if 1).push($_) }).eager;
    is-deeply $r, [0, 1], '($r if 1).push in a map block, typed variable';
}
{
    my $r;
    (^2).map({ (do $r).push($_) }).eager;
    is-deeply $r, [0, 1], '(do $r).push in a map block';
}
{
    my $r;
    (^3).map({ my $q := do { $r }; $q.push($_) }).eager;
    is-deeply $r, [0, 1, 2], 'a bind to a do block in a map block';
}
{
    my $r = 1;
    (^2).map({ (do { $r })++ }).eager;
    is $r, 3, '(do { $r })++ in a map block';
}
{
    my $r;
    <a b>.map({ (do $r){$_} = 3 }).eager;
    is-deeply $r, {a => 3, b => 3}, 'a subscript of (do $r) in a map block';
}
{
    my $r;
    <a b>.first({ (do $r){$_} = 3; False });
    is-deeply $r, {a => 3, b => 3}, 'the same in a first block';
}
{
    my $r = 1;
    (^2).map({ given (do $r) { $_++ } }).eager;
    is $r, 3, 'given (do $r) in a map block';
}
{
    my $r = 1;
    my @x = (^2).map({ $r++; (do $r) });
    is-deeply @x, [2, 3], 'what a map block answers is still copied';
}

# A routine that answers its read-only parameter.
sub same($x) { $x }
{
    my $r;
    dies-ok { (do { same($r) })<a> = 2 }, 'a key of a read-only answer, through a block';
    dies-ok { (do { same($r) })<a><b> = 2 }, 'two keys of a read-only answer, through a block';
    dies-ok { (same($r) if 1)[0] = 2 }, 'an index of a read-only answer, through a statement';
    dies-ok { my $q := same($r); $q<a><b> = 2 }, 'two keys of a name bound to a read-only answer';
    nok $r.defined, 'the variable is untouched';
}
{
    sub mk($p) { my $z := $p; { my $w := $z; my $v := $w; $v = 7; $z }() }
    dies-ok { mk(1) }, 'a name bound twice to a read-only parameter is read-only';
}

# An object without subscripts.
{
    class O { }
    my $r = O.new;
    throws-like { (do $r)<a><b> = 2 }, Exception,
        message => /'does not support associative indexing'/, 'keys of an object, through a block';
    throws-like { $r<a><b> = 2 }, Exception,
        message => /'does not support associative indexing'/, 'keys of an object';
    isa-ok $r, O, 'the object is still there';
}

# The first call of a closure reads what it stored through a `:=`.
{
    sub mk { my $z = [1, 2]; my &c = { my $w := $z; $w = 7; my $k = $z; $k }; &c }
    my &c = mk;
    is-deeply (c(), c()), (7, 7), 'an Array replaced through another name';
}
{
    sub mk { my $z = {a => 1}; my &c = { my $w := $z; $w = 7; my $k = $z; $k }; &c }
    my &c = mk;
    is-deeply (c(), c()), (7, 7), 'a Hash replaced through another name';
}
{
    sub mk { my $z = (1, 2); my &c = { my $w := $z; $w = 7; $z.raku }; &c }
    my &c = mk;
    is-deeply (c(), c()), ('7', '7'), 'a List replaced through another name';
}
{
    sub mk { my $z = [1, 2]; my &c = { my $w := $z; $w = [3]; $z.push(1); $z.elems }; &c }
    my &c = mk;
    is-deeply (c(), c()), (2, 2), 'a method after the store';
}
{
    sub mk($z is copy) { my &c = { my $w := $z; $w = 7; $z.raku }; &c }
    my &c = mk([1, 2]);
    is-deeply (c(), c()), ('7', '7'), 'a copied parameter';
}
{
    my $z = [1, 2];
    my &c = { my $w := $z; $w.push(3); $z.elems };
    is-deeply (c(), c()), (3, 4), 'a push through the other name';
}

# These keep working.
{
    my $r;
    (do $r)<a><b> = 2;
    is-deeply $r, {a => {b => 2}}, 'keys of an undefined variable, through a block';
}
{
    my $r;
    my $q := $r;
    $q<a> = 1;
    is-deeply $r, {a => 1}, 'a key through another name';
}
{
    sub given-copy($x is copy) { $x<a> = 1; $x }
    is-deeply given-copy(Any), {a => 1}, 'a copied parameter vivifies';
}
