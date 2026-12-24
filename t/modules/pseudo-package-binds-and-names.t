use Test;

# The scopes the pseudo packages name: binding a caller's variable, the routines
# of the setting, a dynamic variable by its computed name, and the outermost
# scope of the unit (#23523).

plan 41;

# ---- CALLER:: ----
{
    my $other = 23;
    my sub rebind { $CALLER::foo := $other }
    my $foo is dynamic = 42;
    rebind();
    is $foo, 23, '$CALLER::x := $y binds the variable of the caller';
    ok $foo =:= $other, '... to the container of $y';
    $other = 24;
    is $foo, 24, '... so a later store shows';

    my sub by-key { CALLER::<$bar> := $other }
    my $bar is dynamic = 1;
    by-key();
    ok $bar =:= $other, 'CALLER::<$x> := $y does the same';

    my @list = 1, 2;
    my sub bind-array { CALLER::<@a> := @list }
    my @a is dynamic = 9;
    bind-array();
    push @a, 3;
    is-deeply @list, [1, 2, 3], 'an array of the caller is bound';

    my sub value { ($CALLER::baz := $other) + 1 }
    my $baz is dynamic = 5;
    is value(), 25, 'the bind is an expression';
}

# ---- CORE:: ----
{
    ok CORE::<&infix:<+>>:exists, 'CORE:: holds the operators';
    is CORE::{'&infix:<+>'}(2, 3), 5, '... which can be called';
    ok CORE::.keys.grep(*.starts-with('&infix')).elems > 10, '... and are listed';
    ok SETTING::<&infix:<+>>:exists, 'SETTING:: holds them too';
    nok CORE::<&infix:<nope>>:exists, 'an operator that does not exist is not there';
    sub infix:<mine>($a, $b) { 1 }
    nok CORE::<&infix:<mine>>:exists, 'nor is one of the program';

    my $new = sub ($x) { 99 };
    my $old := &CORE::samecase;
    &CORE::samecase := $new;
    ok &samecase =:= $new, '&CORE::f := $g replaces the routine of the setting';
    ok CORE::<&samecase> =:= $new, '... which the stash shows';
    &CORE::samecase := $old;
    ok &samecase =:= $old, '... until it is bound back';

    CORE::{'&none'} := $new;
    ok &none =:= $new && CORE::<&none> =:= $new, 'CORE::{"&f"} := $g does the same';
    CORE::{'&none'} := &CORE::any;
    my $core = 'CORE';
    &::($core)::none := $new;
    ok &none =:= $new, 'and so does &::("CORE")::f := $g';

    my $v = 5;
    $CORE::_ := $v;
    is $CORE::_, 5, '$CORE::_ can be bound';
    is CORE::<$_>, 5, '... and read as CORE::<$_>';
    is $::($core)::_, 5, '... and by a computed name';
    $::($core)::_ := 6;
    is $CORE::_, 6, '... and bound by a computed name';
}

# ---- DYNAMIC:: ----
{
    my $dyn = 'DYNAMIC';
    my $*x80 = 82;
    is ::($dyn)::('$*x80'), 82, '::("DYNAMIC")::(\'$*x\') reads the dynamic variable';
    sub inner { ::($dyn)::('$*x80') }
    is inner(), 82, '... of a caller';
    ::($dyn)::('$*x80') = 83;
    is $*x80, 83, '... and can be assigned';

    my $plain is dynamic = 3;
    is $DYNAMIC::plain, 3, '$DYNAMIC::x reads a variable without the twigil';
    is $::($dyn)::plain, 3, '... also by a computed name';
    nok DYNAMIC::<$x80>.defined, 'a name without the twigil does not find $*x';
    nok DYNAMIC::<$*plain>.defined, 'nor the other way round';
}

# ---- UNIT:: ----
{
    is EVAL(q[my $o = 3; { my $o = 5; $UNIT::o }]), 3, '$UNIT::x is the outermost $x of the unit';
    is EVAL(q[my $o = 3; { my $o = 5; UNIT::<$o> }]), 3, '... as UNIT::<$x>';
    is EVAL(q[my $u = 'UNIT'; my $o = 3; { my $o = 5; $::($u)::o }]), 3, '... and by a computed name';
    is EVAL(q[my @o = 3, 4; { my @o = 5; @UNIT::o.elems }]), 2, '... for an array';
}

# ---- computed names of arrays and hashes ----
{
    my $p = 'Pack';
    my package Pack { our @a = 1, 2; our %h = k => 3; }
    is-deeply @::($p)::a, [1, 2], '@::($p)::a';
    is %::($p)::h<k>, 3, '%::($p)::h';
}

# ---- the empty name ----
{
    throws-like { $::("").Str }, X::NoSuchSymbol, symbol => '', '$::("") finds nothing';
    throws-like { &::("").Str }, X::NoSuchSymbol, symbol => '', '&::("") finds nothing';
    throws-like { @::("").Str }, X::NoSuchSymbol, symbol => '', '@::("") finds nothing';
}

# A routine is reached through OUTER:: and UNIT:: as a variable is.
sub at-the-unit() { 42 }
{
    is OUTER::<&at-the-unit>(), 42, 'OUTER:: of a block finds a routine of the unit';
    my sub in-the-block() { 1 }
    { is OUTER::<&in-the-block>(), 1, 'OUTER:: finds a routine of the enclosing block' }
}
sub calls-through-unit() { UNIT::<&at-the-unit>() }
is calls-through-unit(), 42, 'UNIT:: in a routine finds a routine of the unit';
sub calls-through-outer() { OUTER::<&at-the-unit>() }
is calls-through-outer(), 42, 'OUTER:: in a routine finds a routine of the unit';
