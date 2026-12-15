use Test;

plan 8;

# `$obj.v = x` where the call reaches a generated `is rw` accessor through a
# deferral: a subclass `is rw` method doing `callsame` (#22266), or a pointy
# block `.wrap`per doing `callsame` (#22267). The accessor's Scalar comes back
# through the deferral and the assignment lands in the attribute.

{
    my class R { has $.v is rw }
    my class S is R { method v() is rw { callsame } }
    my $s = S.new;
    $s.v = 4;
    is $s.v, 4, 'is rw subclass method deferring with callsame is assignable';

    my class S2 is R { method v() is rw { my $x := callsame; $x } }
    my $s2 = S2.new;
    $s2.v = 7;
    is $s2.v, 7, 'a bound callsame result hands the container on';

    my class S3 is R { method v() { callsame } }
    my $s3 = S3.new;
    throws-like { $s3.v = 5 }, X::Assignment::RO, 'a non-rw overriding method refuses';

    my class R4 { has $.v }
    my class S4 is R4 { method v() is rw { callsame } }
    my $s4 = S4.new(v => 1);
    throws-like { $s4.v = 6 }, X::Assignment::RO, 'deferring to a non-rw accessor refuses';
    is $s4.v, 1, 'the refused store changed nothing';
}

{
    my class W { has $.v is rw }
    my $w = W.new;
    $w.v = 1;
    W.^lookup('v').wrap(-> | { callsame });
    $w.v = 5;
    is $w.v, 5, 'a pointy-block wrapper hands the accessor container on';
}

{
    my class W2 { has $.v is rw }
    my $w = W2.new;
    W2.^lookup('v').wrap(sub (|) { callsame });
    throws-like { $w.v = 5 }, X::Assignment::RO, 'a non-rw sub wrapper decontainerizes';
}

{
    my class W3 { has $.v is rw }
    my $w = W3.new;
    W3.^lookup('v').wrap(-> | { my $x = callsame; $x });
    $w.v = 9;
    nok $w.v.defined, 'a wrapper returning its own copy does not write the attribute';
}
