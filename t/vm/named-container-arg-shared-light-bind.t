use Test;

# An untyped Array/Hash passed by name into a plain readonly `$` named
# parameter is bound as the caller's own container on the light call path;
# in-place changes through the parameter still reach the caller.

plan 12;

{
    my @a = 1;
    sub h(:$k) { $k.push(8) }
    h(k => @a) for ^3;
    is-deeply @a, [1, 8, 8, 8], 'sub: push through a named scalar reaches the caller';
}

{
    my %h;
    sub hh(:$m) { $m<x> = 1 }
    hh(m => %h);
    is-deeply %h, {x => 1}, 'sub: hash store through a named scalar reaches the caller';
}

{
    my @a = 1, 2, 3;
    sub r(:$k) { $k.elems }
    is r(k => @a), 3, 'sub: reads the passed array';
    sub idx(:$k, :$i) { $k[$i] }
    is idx(k => @a, i => 1), 2, 'sub: indexes the passed array';
}

{
    my @a = 1, 2;
    sub ro(:$k) { $k = 5 }
    dies-ok { ro(k => @a) }, 'sub: the named scalar stays readonly';
    is-deeply @a, [1, 2], 'sub: the failed assignment left the array alone';
}

{
    my Int @t = 1, 2;
    sub tp(:$k) { $k.push(3) }
    tp(k => @t);
    is-deeply @t, (my Int @ = 1, 2, 3), 'sub: typed array keeps its element type';
    dies-ok { tp(k => @t) for ^1; @t.push('x') }, 'sub: typed array still checks pushes';
}

{
    class C {
        method m(:$k) { $k.push(7) }
        method s(:$k) { $k.elems }
    }
    my @a = 1;
    C.m(k => @a) for ^2;
    is-deeply @a, [1, 7, 7], 'method: push through a named scalar reaches the caller';
    is C.s(k => @a), 3, 'method: reads the passed array';
    my %h = a => 1;
    my method hm(:$m) { $m<b> = 2 }
    C.&hm(m => %h);
    is-deeply %h, {a => 1, b => 2}, 'method: hash store reaches the caller';
}

{
    my @a = 1, 2;
    sub cp(:$k is copy) { $k.push(9); $k.elems }
    is cp(k => @a), 3, 'sub: is copy pushes onto its own scalar view';
}
