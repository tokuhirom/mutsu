use Test;

# ADR-19693 stage 2b: a sigilless parameter's readonly verdict is a fact of
# its frame (the slot window's record), whichever binder bound the frame. A
# readonly one is passed on as a value, so an `is rw` parameter refuses it; a
# writable one relays the caller's container. Expected values are rakudo's.

plan 22;

sub inc($x is rw) { $x++ }

# Positional-light frame.
sub lean(\v) { inc(v) }
{
    my $a = 1;
    lean($a);
    is $a, 2, 'light frame: writable sigilless relays the container';
    throws-like { lean(5) }, X::Parameter::RW, 'light frame: readonly sigilless refuses is rw';
}

# A light frame calling another light frame keeps each frame's own verdict.
sub nested(\v) { lean(v) }
{
    my $a = 1;
    nested($a);
    is $a, 2, 'nested light frames relay the container';
    throws-like { nested(7) }, X::Parameter::RW, 'nested light frames keep readonly';
}

# The verdict is restored to the caller's frame after a call returns.
sub after-call(\v, \w) { lean(w); inc(v) }
{
    my $a = 1;
    my $b = 1;
    after-call($a, $b);
    is "$a $b", '2 2', 'both writable after an inner call returned';
    throws-like { after-call(5, $b) }, X::Parameter::RW,
        'readonly verdict survives an inner call with a writable argument';
}

# General-binder frames: a closure capture, a named parameter, a method, a
# pointy block with two parameters.
sub g1(\v, :$n = 0) { my $f = { v }; inc(v); $f() }
{
    my $a = 1;
    is g1($a, :n(1)), 2, 'general frame: the capture sees the write';
    is $a, 2, 'general frame: writable sigilless relays the container';
    throws-like { g1(5, :n(1)) }, X::Parameter::RW, 'general frame: readonly sigilless refuses is rw';
}

class C { method m(\v) { inc(v); v } }
{
    my $a = 1;
    is C.m($a), 2, 'method frame: the parameter sees the write';
    is $a, 2, 'method frame: writable sigilless relays the container';
    throws-like { C.m(5) }, X::Parameter::RW, 'method frame: readonly sigilless refuses is rw';
}

my &pb = -> \v, $w { inc(v) };
{
    my $a = 1;
    pb($a, 2);
    is $a, 2, 'pointy block: writable sigilless relays the container';
    throws-like { pb(5, 2) }, X::Parameter::RW, 'pointy block: readonly sigilless refuses is rw';
}

# One readonly and one writable parameter in the same frame.
sub g3(\a, \b) { inc(a); inc(b) }
{
    my $a = 1;
    throws-like { g3($a, 5) }, X::Parameter::RW, 'the readonly parameter refuses';
    is $a, 2, 'the writable parameter before it wrote through';
}

# Multi dispatch: an `is rw` candidate does not match a readonly argument.
multi mm($x is rw) { 'rw' }
multi mm($x) { 'ro' }
sub g4(\v) { my $f = { v }; mm(v) }
{
    my $a = 1;
    is g4(5), 'ro', 'a readonly sigilless picks the readonly candidate';
    is g4($a), 'rw', 'a writable sigilless picks the rw candidate';
}

# Assignment to a readonly sigilless parameter dies; to a writable one writes.
sub assign(\v) { v = 3 }
{
    my $a = 1;
    assign($a);
    is $a, 3, 'assignment through a writable sigilless parameter';
    throws-like { assign(5) }, X::Assignment::RO, 'assignment to a readonly sigilless parameter';
}

# More than four sigilless parameters (the old per-frame name record held four).
sub five(\a, \b, \c, \d, \e) { inc(e) }
{
    my $a = 1;
    five(1, 2, 3, 4, $a);
    is $a, 2, 'fifth sigilless parameter relays the container';
    throws-like { five(1, 2, 3, 4, 5) }, X::Parameter::RW, 'fifth sigilless parameter readonly';
}
