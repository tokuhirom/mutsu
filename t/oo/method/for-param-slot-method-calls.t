use Test;

# A `for ... -> $p` loop whose body calls methods binds `$p` only in its own
# slot (#19625): the parameter's readonly-ness is a fact of that slot, not of
# a per-iteration env mark. Every expected value here is rakudo 2026.11's.

plan 19;

# A mutating method with an `is rw` invocant is refused on the readonly
# parameter, as on any other readonly value.
throws-like {
    for <ab cd> -> $w { $w.subst-mutate('a', 'X') }
}, X::Multi::NoMatch, 'subst-mutate on a readonly loop parameter dies';

{
    my @a = <ab cd>;
    my $died = 0;
    for @a -> $v {
        try { for @a -> $w { $w.subst-mutate('a', 'X') } }
        $died++ if $!;
    }
    is $died, 2, 'the mutating method dies every time';
    is-deeply @a, [<ab cd>], 'the source is left alone';
}

# `<->` and `is rw` parameters still write through.
{
    my @a = <ab cd>;
    for @a <-> $w { $w = $w.uc }
    is-deeply @a, [<AB CD>], '<-> parameter with a method call writes through';
    for @a -> $w is rw { $w = $w.lc ~ $w.chars }
    is-deeply @a, [<ab2 cd2>], 'is rw parameter with a method call writes through';
}

# A method call on an aggregate held by the parameter mutates that aggregate.
{
    my @l = [1], [2];
    for @l -> $w { $w.push(9) }
    is-deeply @l, [[1, 9], [2, 9]], 'push through a readonly parameter reaches the element';
}

# Closures created in an iteration keep that iteration's value.
{
    my @f;
    for 1..3 -> $i { @f.push({ $i * 10 }); $i.Str }
    is-deeply @f».(), [10, 20, 30], 'closures capture each iteration';
}

# Nested loops, each parameter with method calls.
{
    my @out;
    for 1..2 -> $i { for <x y> -> $j { @out.push: $i.Str ~ $j.uc } }
    is-deeply @out, [<1X 1Y 2X 2Y>], 'nested loops';
}

# The parameter shadows an outer variable of the same name, which the loop
# leaves alone.
{
    my $w = 'outer';
    my $s = '';
    for <a b> -> $w { $s ~= $w.uc }
    is $s, 'AB', 'the parameter is read through its slot';
    is $w, 'outer', 'the outer variable of the same name is untouched';
}

# User methods and subs called with values derived from the parameter.
{
    my class K { has $.n; method v { $!n * 2 } }
    my $s = 0;
    for K.new(n => 1), K.new(n => 2) -> $k { $s += $k.v }
    is $s, 6, 'user method on the parameter';
    sub ff($x) { $x ~ '?' }
    my $o = '';
    for <m n> -> $q { $o ~= ff($q.uc) }
    is $o, 'M?N?', 'sub call with a value built from the parameter';
}

# A sub with an `is rw` parameter, called with a value derived from the
# loop parameter, writes only its own argument.
{
    sub g($k is rw) { $k = 1 }
    my $t = 0;
    for 1..2 -> $i { my $x = $i.Int; g($x); $t += $x }
    is $t, 2, 'an is rw callee writes the body variable';
}

# An element store of the source does not change the bound value.
{
    my @arr = <p q>;
    my $s = '';
    for @arr -> $e { @arr[0] = 'Z'; $s ~= $e.uc }
    is $s, 'PQ', 'the parameter holds the value it was bound to';
}

# Per-iteration lifetime under a DESTROY (#19557): a body-declared object
# dies with its iteration.
{
    my @log;
    my $made = 0;
    my class Obj { has $.n; submethod DESTROY { @log.push: $!n } }
    sub run() {
        for 1..1000 -> $i {
            $*VM.request-garbage-collection;
            if @log.elems == 0 { $made++; my $o = Obj.new(n => $i.Int); }
            last if @log.elems;
        }
        "$made made, {+@log} destroyed"
    }
    is (await start { run() }), '1 made, 1 destroyed', 'DESTROY with a slot-only parameter';
}

# `.VAR` still names the parameter.
{
    my $n = '';
    for <a> -> $w { $n = $w.VAR.^name }
    is $n, 'Scalar', '.VAR on the loop parameter';
}

# `my $r = $p` takes the parameter's aggregate: a push through `$r` reaches
# the element, each iteration its own.
{
    my @rows = [1], [2];
    for @rows -> $row { my $r = $row; $r.push(9) }
    is-deeply @rows, [[1, 9], [2, 9]], 'a scalar copy of the parameter shares its aggregate';
    my %hs = a => {x => 1};
    for %hs.values -> $h { my $r = $h; $r<y> = $h.elems }
    is-deeply %hs, {a => {x => 1, y => 1}}, 'a hash held by the parameter, through a copy';
}

# An undefined parameter cannot be vivified by `Any`'s growing rows: the
# parameter is readonly.
throws-like { for (Array,) -> $t { $t.push(1) } }, X::AdHoc,
    message => 'Cannot assign to a readonly variable or a value',
    'push on a type object held by the parameter';
