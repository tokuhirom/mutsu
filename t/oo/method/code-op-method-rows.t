use Test;

# ADR-11276 §9.219: the `Routine`/`Code` rows pass a `CodeOp` to the body for
# the receiver's kind (a `Sub`, a method object, a regex value). Each row is
# checked through a literal and a dynamic method name.

plan 6;

subtest 'wrap / is-wrapped / unwrap of a Sub', {
    plan 6;
    sub greet($n) { "hi $n" }
    nok &greet.is-wrapped, 'not wrapped yet';
    my $h = &greet.wrap(-> $n { callsame() ~ '!' });
    is greet('a'), 'hi a!', 'wrap';
    ok &greet.is-wrapped, 'is-wrapped';
    my $m = 'unwrap';
    &greet."$m"($h);
    is greet('a'), 'hi a', 'unwrap through a dynamic name';
    $m = 'wrap';
    &greet."$m"(-> $n { callsame() ~ '?' });
    is greet('b'), 'hi b?', 'wrap through a dynamic name';
    $m = 'is-wrapped';
    ok &greet."$m"(), 'is-wrapped through a dynamic name';
}

subtest 'wrap / unwrap of a method object', {
    plan 4;
    my class C { method m { 'm' } }
    my $meth = C.^find_method('m');
    my $h = $meth.wrap(method { 'w' ~ callsame });
    is C.m, 'wm', 'wrap';
    ok $meth.is-wrapped, 'is-wrapped';
    my $m = 'unwrap';
    $meth."$m"($h);
    is C.m, 'm', 'unwrap through a dynamic name';
    nok $meth.is-wrapped, 'no longer wrapped';
}

subtest 'candidates / dispatchees / cando', {
    plan 5;
    multi f(Int $x) { 'int' }
    multi f(Str $x) { 'str' }
    is &f.candidates.elems, 2, 'candidates';
    my $m = 'candidates';
    is &f."$m"().elems, 2, 'candidates through a dynamic name';
    is &f.cando(\(1)).elems, 1, 'cando';
    $m = 'cando';
    is &f."$m"(\('a'))[0]('a'), 'str', 'cando through a dynamic name';
    is /a/.candidates.elems, 1, 'a regex value is its own candidate';
}

subtest 'rw', {
    plan 3;
    my $x = 1;
    sub plain { $x }
    sub lvalue is rw { $x }
    nok &plain.rw, 'a plain routine';
    ok &lvalue.rw, 'an is rw routine';
    my $m = 'rw';
    ok &lvalue."$m"(), 'rw through a dynamic name';
}

subtest 'assuming', {
    plan 3;
    sub add($a, $b) { $a + $b }
    is &add.assuming(1)(2), 3, 'a Sub';
    my $m = 'assuming';
    is &add."$m"(10)(2), 12, 'through a dynamic name';
    my class D { method twice($n) { 2 * $n } }
    is D.^find_method('twice').assuming(D)(4), 8, 'a method object';
}

subtest "a regex value's Routine answers", {
    plan 5;
    nok /a/.multi, 'multi';
    nok /a/.yada, 'yada';
    nok /a/.rw, 'rw';
    is /a/.package.^name, 'Mu', 'package';
    is /a/.precedence, '', 'precedence';
}
