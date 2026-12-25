use v6;
use Test;

# `CALLER::<$x>`, `DYNAMIC::<$*x>`, `OUTER::<$y>` name a variable: a bind, an
# `is raw` routine and an `is rw` parameter get its container, not its value
# (#23955).

plan 39;

sub bind-caller() { my $q := CALLER::<$zz>; $q = 7 }
sub bind-caller-var() { my $q := $CALLER::zz; $q = 7 }
sub bind-callers() { my $q := CALLERS::<$zz>; $q = 7 }
sub bind-key($key) { my $q := CALLER::{$key}; $q = 7 }
sub bind-callers-key($key) { my $q := CALLERS::{$key}; $q = 7 }

{ my $zz is dynamic = 42; bind-caller; is $zz, 7, 'my $q := CALLER::<$zz>' }
{ my $zz is dynamic = 42; bind-caller-var; is $zz, 7, 'my $q := $CALLER::zz' }
{ my $zz is dynamic = 42; bind-callers; is $zz, 7, 'my $q := CALLERS::<$zz>' }
{ my $zz is dynamic = 42; bind-key '$zz'; is $zz, 7, 'my $q := CALLER::{$key}' }
{ my $zz is dynamic = 42; bind-callers-key '$zz'; is $zz, 7, 'my $q := CALLERS::{$key}' }

{
    my sub read() { my $q = CALLER::<$zz>; $q = 7 }
    my $zz is dynamic = 42;
    read;
    is $zz, 42, 'my $q = CALLER::<$zz> copies the value';
}
{
    my sub two-out() { my $q := CALLER::CALLER::<$zz>; $q = 7 }
    my sub between() { two-out; 1 }
    my $zz is dynamic = 42;
    between;
    is $zz, 7, 'CALLER::CALLER::<$zz>';
}
{
    my Int $zz is dynamic = 42;
    my sub mistype() { my $q := CALLER::<$zz>; $q = "a" }
    mistype;
    CATCH {
        default {
            isa-ok $_, X::TypeCheck, 'the declared type is checked through the container';
            is $zz, 42, 'and the variable keeps its value';
        }
    }
}
{
    my sub missing() { my $q := CALLER::<$nope>; $q }
    ok missing() === Nil, 'a variable the caller lacks is Nil';
}

sub raw-caller() is raw { CALLER::<$zz> }
sub raw-callers() is raw { CALLERS::<$zz> }
sub raw-caller-var() is raw { $CALLER::zz }
sub rw-caller() is rw { CALLER::<$zz> }
{ my $zz is dynamic = 42; raw-caller() = 5; is $zz, 5, 'CALLER::<$zz> from an is raw sub' }
{ my $zz is dynamic = 42; raw-callers() = 5; is $zz, 5, 'CALLERS::<$zz> from an is raw sub' }
{ my $zz is dynamic = 42; raw-caller-var() = 5; is $zz, 5, '$CALLER::zz from an is raw sub' }
{ my $zz is dynamic = 1; rw-caller()++; rw-caller() += 5; is $zz, 7, 'an is rw sub under ++ and +=' }

{
    my sub inc($x is rw) { $x++ }
    my sub pass() { inc(CALLER::<$zz>) }
    my $zz is dynamic = 42;
    pass;
    is $zz, 43, 'an is rw parameter';
}
{
    my sub loop-over() { $_ = 9 for CALLER::<$zz> }
    my $zz is dynamic = 42;
    loop-over;
    is $zz, 9, 'the topic of a for';
}
{
    my sub element() { my %h; %h<a> := CALLER::<$zz>; %h<a> = 9 }
    my $zz is dynamic = 42;
    element;
    is $zz, 9, 'an element bound to it';
}
{
    my sub pair() { my $p = a => CALLER::<$zz>; $p.value = 9 }
    my $zz is dynamic = 42;
    pair;
    is $zz, 9, 'the value of a Pair';
}
{
    my sub list() { (CALLER::<$zz>, 1)[0] = 9 }
    my $zz is dynamic = 42;
    list;
    is $zz, 9, 'an item of a List';
}
{
    my sub reflect() { CALLER::<$zz>.VAR.name, CALLER::<$zz>.VAR.^name }
    my $zz is dynamic = 42;
    is-deeply reflect(), ('$zz', 'Scalar'), '.VAR';
}
{
    my sub keeper() { my $q := CALLER::<$zz>; -> { $q = 8 } }
    my $zz is dynamic = 42;
    my $later = keeper;
    $zz = 3;
    is $zz, 3, 'the variable is written after it was bound';
    $later();
    is $zz, 8, 'a closure keeps the container';
}
{
    my sub step() { my $q := CALLER::<$i>; $q += 10 }
    my @seen;
    loop (my $i is dynamic = 0; $i < 30; $i++) { @seen.push: $i; step }
    is @seen, [0, 11, 22], 'the variable of a loop';
}
{
    my sub step() { my $q := CALLER::<$zz>; $q = $q + 1 }
    my sub nested(:$n) { my $zz is dynamic = $n; step; ($zz, |(nested(n => $n - 1) if $n)) }
    is nested(n => 3), (4, 3, 2, 1), 'each frame of a recursion has its own';
}

# dynamic variables
{
    my sub bind-dynamic() { my $q := CALLER::<$*zz>; $q = 7 }
    my $*zz = 42;
    bind-dynamic;
    is $*zz, 7, 'my $q := CALLER::<$*zz>';
}
sub raw-dynamic() is raw { DYNAMIC::<$*zz> }
sub raw-plain() is raw { $*zz }
sub raw-out() is raw { $*OUT }
{
    my $*zz = 42;
    raw-dynamic() = 7;
    is $*zz, 7, 'DYNAMIC::<$*zz> from an is raw sub';
    raw-plain() = 8;
    is $*zz, 8, '$*zz from an is raw sub';
    { my $*zz = 1; raw-plain() = 2; is $*zz, 2, 'the nearest one' }
    is $*zz, 8, 'and only that';
}
{
    my sub own() is raw { my $*zz = 3; $*zz }
    my $*zz = 42;
    my $q := own;
    $q = 5;
    is $*zz, 42, "a sub's own dynamic variable is not the caller's";
}
isa-ok raw-out(), IO::Handle, 'a dynamic variable of the process';
{
    my sub absent() { my $q := DYNAMIC::<$*nope>; $q }
    ok absent() === Nil, 'a dynamic variable nobody has is Nil';
}

# enclosing scopes
{
    my $y = 5;
    my sub outer() is raw { OUTER::<$y> }
    my sub outer-var() is raw { $OUTER::y }
    my sub outers() is raw { OUTERS::<$y> }
    outer() = 6;
    is $y, 6, 'OUTER::<$y> from an is raw sub';
    outer-var() = 7;
    is $y, 7, '$OUTER::y from an is raw sub';
    outers() = 8;
    is $y, 8, 'OUTERS::<$y> from an is raw sub';
    { my $p = a => OUTER::<$y>; $p.value = 9 }
    is $y, 9, 'OUTER::<$y> as the value of a Pair';
    { is OUTER::<$y>.VAR.name, '$y', 'OUTER::<$y>.VAR' }
}

# A dynamic variable is found through the frames, not in the scope's own slots.
{
    sub run-it(&code) { my $*x = 1; code() }
    my $*x = 7;
    is run-it({ OUTER::<$*x> }), 7, 'OUTER::<$*x> from a block called elsewhere';
    { my $*x = 2; is OUTER::<$*x>, 7, 'OUTER::<$*x> past a declaration of its own' }
}
