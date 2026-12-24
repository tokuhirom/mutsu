use Test;

# Stores through a scope pseudo-package (#23434): to a variable declared further
# down, under a key only the run time knows, and through a caller's scopes.

plan 46;

# A variable declared after the routine that writes it.
{
    my sub f { OUTER::<$d> = 5 }
    my $d = 1;
    f;
    is $d, 5, 'OUTER::<$d> declared later';
}
{
    my sub f { OUTERS::<$d> = 5 }
    my $d = 1;
    f;
    is $d, 5, 'OUTERS::<$d> declared later';
}
{
    my sub f { LEXICAL::<$d> = 5 }
    my $d = 1;
    f;
    is $d, 5, 'LEXICAL::<$d> declared later';
}
{
    my sub f { $OUTER::d++ }
    my $d = 1;
    f; f;
    is $d, 3, '$OUTER::d++ declared later';
}
{
    my sub f { @OUTER::d.push(6) }
    my @d = 1;
    f;
    is-deeply @d, [1, 6], '@OUTER::d.push declared later';
}
{
    my sub f { %OUTER::d<a> = 6 }
    my %d;
    f;
    is-deeply %d, {a => 6}, '%OUTER::d<a> declared later';
}
{
    my sub f { OUTER::<@d> = 3, 4 }
    my @d = 1;
    f;
    is-deeply @d, [3, 4], 'OUTER::<@d> declared later';
}
{
    my sub f { $OUTER::d }
    my $d = 1;
    is f, 1, 'a read of a variable declared later';
    $d = 2;
    is f, 2, '... sees its changes';
}
{
    my sub f { OUTER::<$d> = "x" }
    my Int $d = 1;
    throws-like { f }, X::TypeCheck::Assignment, 'the type of a later declaration is checked';
}
{
    { OUTER::<$d> = 5 }
    my $d = 1;
    is $d, 1, 'the initializer replaces a value stored before it';
}

# The root stash.
{
    my $x = 1;
    { ::<$x> = 5 }
    is $x, 5, '::<$x> = 5';
    { ::<$x>++ }
    is $x, 6, '::<$x>++';
}

# A key that only the run time knows.
my $k = '$d';
{
    my $d = 1;
    MY::{$k} = 3;
    is $d, 3, 'MY::{$k}';
    { OUTER::{$k} = 4 }
    is $d, 4, 'OUTER::{$k}';
    { OUTERS::{$k} = 5 }
    is $d, 5, 'OUTERS::{$k}';
    { LEXICAL::{$k} = 6 }
    is $d, 6, 'LEXICAL::{$k}';
    { ::{$k} = 7 }
    is $d, 7, '::{$k}';
    { CALLERS::{$k} = 8 }
    is $d, 8, 'CALLERS::{$k} in a block';
    MY::{$k}++;
    is $d, 9, 'MY::{$k}++';
    MY::{$k} += 3;
    is $d, 12, 'MY::{$k} += 3';
    my sub f { OUTER::{$k} = 13 }
    f;
    is $d, 13, 'OUTER::{$k} in a routine';
    MY::{$k} := 14;
    is $d, 14, 'MY::{$k} :=';
}
{
    my @d = 1;
    MY::{'@' ~ 'd'} = 3, 4;
    is-deeply @d, [3, 4], 'an Array under a run-time key';
}
{
    my Int $d = 1;
    throws-like { OUTER::{$k} = "x" }, X::TypeCheck::Assignment, 'the type is checked';
    dies-ok { OUTER::{'$nosuch'} = 1 }, 'a key no variable has';
    dies-ok { MY::{$k} = 1 }, 'MY:: is this scope alone';
    dies-ok { MY::<$d> = 1 }, '... with a literal key as well';
    is $d, 1, '... and nothing was stored';
}
{
    my $d;
    { OUTER::<$d> //= 7 }
    is $d, 7, 'OUTER::<$d> //= 7';
    MY::<$d> &&= 8;
    is $d, 8, 'MY::<$d> &&= 8';
    $d = 0;
    MY::{$k} ||= 9;
    is $d, 9, 'MY::{$k} ||= 9';
}

# Callers.
{
    my sub f { CALLERS::{$k} = 3 }
    my sub g { my $d is dynamic = 1; f; $d }
    is g, 3, 'CALLERS::{$k}';
}
{
    my sub f { CALLER::{$k}++ }
    my sub g { my $d is dynamic = 1; f; $d }
    is g, 2, 'CALLER::{$k}++';
}
{
    my sub f { CALLER::{$k} = 3 }
    my sub g { my $d = 1; f; $d }
    throws-like { g }, X::Caller::NotDynamic, 'CALLER::{$k} of a variable that is not dynamic';
}
{
    my sub f { CALLER::{'@d'} = 5, 6 }
    my sub g { my @d is dynamic = 1; f; @d }
    is-deeply g, [5, 6], 'an Array through CALLER::{$k}';
}
{
    my sub f { CALLERS::<$d> := 4 }
    my sub g { my $d is dynamic = 1; f; $d }
    dies-ok { g }, 'a bind through CALLERS:: is refused';
}

# A caller's outer scopes.
{
    my $d = 1;
    my sub f { CALLER::OUTER::<$d> = 5 }
    my sub g { f }
    g;
    is $d, 5, 'CALLER::OUTER::<$d>';
    my sub f2 { $CALLER::OUTER::d = 6 }
    my sub g2 { f2 }
    g2;
    is $d, 6, '$CALLER::OUTER::d';
    my sub f3 { CALLERS::OUTERS::<$d> = 7 }
    my sub g3 { my $d = 3; f3; $d }
    is g3, 3, 'CALLERS::OUTERS::<$d> passes over the caller\'s own $d';
    is $d, 7, '... to the one around it';
    my sub f4 { CALLER::OUTER::<$d> }
    my sub g4 { f4 }
    is g4, 7, 'the read of CALLER::OUTER::<$d>';
}
{
    my @d = 1;
    my sub f { CALLER::OUTER::<@d>.push(6) }
    my sub g { f }
    g;
    is-deeply @d, [1, 6], 'CALLER::OUTER::<@d>.push';
}
{
    my sub f { CALLER::OUTER::<$nosuch> = 5 }
    my sub g { f }
    dies-ok { g }, 'CALLER::OUTER:: of a name that scope lacks';
}

# A closure that calls: its scopes hold the variable.
{
    my sub f {
        my $d is dynamic = 1;
        my sub w { CALLERS::<$d> = 5 }
        my &c = { w };
        c();
        $d
    }
    is f, 5, 'CALLERS::<$d> through a closure';
    my sub r {
        my $d is dynamic = 1;
        my sub w { CALLERS::<$d> }
        my &c = { w };
        c()
    }
    is r, 1, '... and the read';
}
