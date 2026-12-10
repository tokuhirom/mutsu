use Test;

# A proto's `{*}` redispatches with the containers the call bound
# (ADR-19693 D1): an `is rw` candidate writes the caller's variable, whether
# the proto has a body or is `{*}`-only, and whether it is a sub or a method
# called with a variable argument. The caller's variable keeps its type.

plan 10;

class D {
    proto method body(|) { {*} }
    multi method body($x is rw) { $x = 44 }

    proto method only(|) {*}
    multi method only($x is rw) { $x = 43 }

    proto method dyn(|) { my $*DEPTH = 1; {*} }
    multi method dyn($x is rw, $y) { $x = $y + $*DEPTH }

    proto method typed(|) { {*} }
    multi method typed($x is rw) { $x = "str" }

    proto method relay(|) { {*} }
    multi method relay(Int:D $n) { my $t = $n; self.body($t); $t }
}

proto sub ps(|) { {*} }
multi sub ps($x is rw) { $x = 45 }

proto sub pt(|) { my $*I = 1; {*} }
multi sub pt($x is rw, $y) { $x = $y + $*I }

{
    my $v = 1;
    D.body($v);
    is $v, 44, 'a proto method body redispatches to an is rw candidate';
}
{
    my $v = 1;
    D.only($v);
    is $v, 43, 'a {*}-only proto method reaches an is rw candidate';
}
{
    my $v = 1;
    D.dyn($v, 5);
    is $v, 6, 'a proto method body declaring a dynamic redispatches';
}
{
    my Int $v = 1;
    throws-like { D.typed($v) }, X::TypeCheck::Assignment,
        'the caller variable keeps its type through the proto';
    is $v, 1, 'the refused write leaves the variable';
}
is D.relay(3), 44, 'a candidate relaying its own variable through the proto';
{
    my $v = 1;
    ps($v);
    is $v, 45, 'a proto sub body redispatches to an is rw candidate';
}
{
    my $v = 1;
    pt($v, 5);
    is $v, 6, 'a proto sub body declaring a dynamic redispatches';
}
sub inner() { my $v = 1; D.body($v); $v }
is inner(), 44, 'the caller is a sub frame';
{
    my $v = 1;
    my $c = { $v };
    D.body($v);
    is $c(), 44, 'a closure over the variable sees the write';
}
