use Test;

# A readonly `if`/`with`/`orwith` pointy parameter binds no container, so it
# does not bind to an `is rw` parameter (#20922, ADR-19693 D2).

plan 14;

class D {
    proto method p(|) {*}
    multi method p($x is rw) { $x = 9 }
    method j($x is rw) { $x = 8 }
}
sub r($x is rw) { $x = 7 }
sub raw-ok($x is raw) { $x }

throws-like { if 3 -> $t { r($t) } }, X::Parameter::RW,
    'if pointy param refused by an is rw sub parameter';
throws-like { if 3 -> $t { D.j($t) } }, X::Parameter::RW,
    'if pointy param refused by an is rw method parameter';
throws-like { if 3 -> $t { D.p($t) } }, X::Multi::NoMatch,
    'if pointy param matches no is rw multi candidate through a proto';
throws-like { with 3 -> $t { r($t) } }, X::Parameter::RW,
    'with pointy param refused by an is rw parameter';
throws-like { with Nil { } orwith 4 -> $t { r($t) } }, X::Parameter::RW,
    'orwith pointy param refused by an is rw parameter';
throws-like { if 0 { } else -> $t { r($t) } }, X::Parameter::RW,
    'else pointy param refused by an is rw parameter';
throws-like { if 3 -> $t { my $c = { r($t) }; $c() } }, X::Parameter::RW,
    'a closure capturing the pointy param passes a value too';
throws-like { if 3 -> Int $t { r($t) } }, X::Parameter::RW,
    'a typed pointy param is readonly too';

{
    my $got;
    if 3 -> $t { $got = raw-ok($t) }
    is $got, 3, 'an is raw parameter binds the pointy param value';
}

{
    my $t = 1;
    if 3 -> $t { }
    r($t);
    is $t, 7, 'an outer same-named variable stays writable after the block';
}

{
    my $t = 1;
    with 5 -> $t { }
    D.j($t);
    is $t, 8, 'an outer same-named variable is still an rw method argument';
}

{
    my $x = 3;
    with $x -> $t is rw { $t = 5 }
    is $x, 5, 'an is rw with pointy param still writes the source';
}

{
    my $seen;
    if 3 -> $t is copy { r($t); $seen = $t }
    is $seen, 7, 'an is copy pointy param is a writable copy';
}

{
    my $seen;
    sub s($t) { D.p($t); CATCH { default { $seen = .^name } } }
    s(3);
    is $seen, 'X::Multi::NoMatch', 'a readonly routine parameter is unchanged';
}
