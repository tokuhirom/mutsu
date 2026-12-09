use Test;

# `StateVarInit` mirrors a state variable into the env, and publishes its
# `__mutsu_state_key::` metadata entry, only when something can read them
# (#7573). These pin that every way of reaching a state variable still sees
# the one persisted container.

plan 17;

# An anonymous state variable in a routine counts across calls.
{
    sub tick() { $++ }
    tick() for ^4;
    is tick(), 4, 'anonymous state persists across calls';
}

# The hot shape from S04-declarations/state.t.
{
    sub foo() { $ = 42 }
    my $last;
    for ^1000 { $last = foo() }
    is $last, 42, 'anonymous state assigned in a loop of calls';
}

# An anonymous state variable read by a thunk compiled as a nested closure.
{
    sub thunked() { ($++ for ^3).join(',') }
    is thunked(), '0,1,2', 'anonymous state inside a statement-modifier thunk';
    is thunked(), '3,4,5', '... persists across calls through the thunk';
}

# Anonymous state in `xx` and `andthen` thunks.
{
    sub rep() { (++$ xx 3).join(',') }
    is rep(), '1,2,3', 'anonymous state in an xx thunk';
    is rep(), '4,5,6', '... persists across calls';
}

# A named state variable captured by a closure that writes it.
{
    sub mk() { state $n = 0; -> { $n++ } }
    my &c = mk();
    c() for ^3;
    is mk()(), 3, 'a closure write reaches the persisted state variable';
}

# A named state variable reached by EVAL.
{
    use MONKEY-SEE-NO-EVAL;
    sub ev() { state $n = 10; EVAL '$n++'; $n }
    ev();
    is ev(), 12, 'EVAL sees and updates the state variable';
}

# A named state variable read through a symbolic lookup.
{
    sub sym() { state $k = 5; $k++; ::('$k') }
    sym();
    is sym(), 7, 'symbolic lookup reads the persisted state variable';
}

# A state aggregate assigned right after its initialization.
{
    sub agg() { state @a; @a = 9, 8 if !@a; @a.push(1); @a.elems }
    agg();
    is agg(), 4, 'a state array keeps its elements across calls';
}

# Anonymous state in a block run by each iteration of a loop.
{
    my @seen;
    for ^3 { @seen.push: $++ }
    is @seen.join(','), '0,1,2', 'anonymous state in a loop body counts per iteration';
}

# A gather body naming a state variable by name.
{
    sub g() { state $n = 0; gather { take $n++ for ^2 } }
    g().eager;
    is g().eager.join(','), '2,3', 'a gather body updates the state variable';
}

# Readers in other frames and pseudo-packages.
{
    sub h() { state $m = 1; $m++; sub inner() { $OUTER::m }; inner() }
    h();
    is h(), 3, 'a nested routine reads the state variable through OUTER::';
    sub k() { state $q = 7; $q++; MY::<$q> }
    k();
    is k(), 9, 'MY:: reads the state variable';
    sub dyn() { state $*d = 1; $*d++; reader() }
    sub reader() { $*d }
    dyn();
    is dyn(), 3, 'a callee reads a dynamic state variable';
    sub w() { state $z = 0; $z++; (1, 2).map({ $z }).join }
    w();
    is w(), '22', 'a closure reads the state variable';
    sub cf() { state &f = -> { 'called' }; f() }
    cf();
    is cf(), 'called', 'a state code variable is callable by name';
}
