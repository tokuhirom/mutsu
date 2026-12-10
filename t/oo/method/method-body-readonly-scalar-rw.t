use Test;

# Inside a method body, a scalar with no container of its own (a readonly
# `if`/`with` pointy parameter, `my $x := 5`) does not bind to an `is rw`
# parameter, the same as in a sub or the mainline (ADR-19693 D2, #20922).

plan 8;

sub r($x is rw) { $x = 7 }

class K {
    proto method p(|) {
        if True { {*} } else { {*} }
    }
    multi method p($x is rw) { $x = 9 }
    multi method p(Int:D $x) { "int:$x" }
    method h($x is rw) { $x = 8 }

    method sub-arg($v)    { if $v -> $t { r($t) } }
    method method-arg($v) { with $v -> $t { self.h($t) } }
    method proto-arg($v)  { if $v -> $t { self.p($t) } }
    method value-bound    { my $x := 5; r($x) }
    method rebound {
        my $y = 2;
        my $x := 5;
        $x := $y;
        r($x);
        $y
    }
    method outer-after($v) {
        my $t = 1;
        if $v -> $t { }
        r($t);
        $t
    }
    method closure-arg($v) { if $v -> $t { my &c = { r($t) }; c() } }
}

throws-like { K.sub-arg(3) }, X::Parameter::RW,
    'a method body if pointy param is refused by an is rw sub parameter';
throws-like { K.method-arg(3) }, X::Parameter::RW,
    'a method body with pointy param is refused by an is rw method parameter';
is K.proto-arg(3), 'int:3',
    'through a proto with a body, the is rw candidate does not match';
throws-like { K.value-bound }, X::Parameter::RW,
    'a value-bound scalar of a method body is refused by is rw';
is K.rebound, 7, 'a scalar the method body rebinds to a container stays writable';
is K.outer-after(3), 7, 'an outer same-named variable is writable after the block';
throws-like { K.closure-arg(3) }, X::Parameter::RW,
    'a closure in the method body passes the pointy param as a value';

{
    my $seen = 'no';
    my $w = 1;
    $seen = K.h($w);
    is $w, 8, 'a plain variable is still an rw method argument';
}
