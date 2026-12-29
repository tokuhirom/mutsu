use Test;

# Names of lexical types in error messages, stores to the name of a type,
# type objects of buffers, normalization types and roles that need arguments.
# Every expectation was checked against Rakudo.

plan 15;

subtest 'a lexical class is named as written' => {
    plan 4;
    my class P { has $.a; method raw { $!a } }
    throws-like { P.a }, Exception, message => /"'P' type object" | "a P type object"/;
    throws-like { P.nosuch }, X::Method::NotFound, message => /"type 'P'"/;
    throws-like { my \x = P; x = 5 }, X::Assignment::RO,
        message => "Cannot modify an immutable 'P' type object";
    throws-like { sleep P.new }, X::Multi::NoMatch, message => /'Numeric(P:D: )'/;
}

subtest 'the name of a type is no variable' => {
    plan 5;
    my class P { }
    throws-like { P = 5 }, X::Assignment::RO, message => /"'P' type object"/, 'P = 5';
    throws-like { P<a> = 5 }, X::Assignment::RO, message => /"'P' type object"/, 'P<a> = 5';
    throws-like { Int<a> = 5 }, X::Assignment::RO, message => /"'Int' type object"/, 'Int<a> = 5';
    throws-like { push P, 1 }, X::Assignment::RO, message => /"'P' type object"/, 'push P, 1';
    ok P === P, 'the class is unchanged';
}

subtest 'a variable that holds a type object still takes elements' => {
    plan 2;
    my class P { }
    my $v = Any;
    push $v, 1;
    is-deeply $v, [1], 'push $v, 1';
    my $h;
    $h<a> = 5;
    is-deeply $h, { a => 5 }, '$h<a> = 5';
}

{
    my @seen;
    my class Own { method ASSIGN-KEY($k, $v) { @seen.push: "$k=$v" } }
    Own<a> = 5;
    is-deeply @seen, ['a=5'], 'a type object with its own ASSIGN-KEY takes the store';
}

subtest 'normalization types are made from a string only' => {
    plan 5;
    for NFC, NFD, NFKC, NFKD -> $form {
        throws-like { $form.new(65) }, X::AdHoc,
            message => "Cannot create an { $form.^name } directly";
    }
    my class Sub is NFC { }
    throws-like { Sub.new }, X::AdHoc, message => 'Cannot create an NFC directly';
}

subtest 'code point labels' => {
    plan 5;
    is uniparse('<control-000A>'), "\n", '<control-...>';
    is uniparse('<PRIVATE-USE-E000>').ord, 0xE000, 'any case';
    is uniparse('<reserved-0378>, <control-41>'), "\x[378]A", 'several';
    is uniparse('<control-ZZ>').^name, 'Failure', 'not a number';
    is uniparse('<nosuch-0041>').^name, 'Failure', 'not a label';
}

subtest 'an empty Buf answers a Failure' => {
    plan 5;
    my $empty = Buf.new;
    fails-like { $empty.pop }, X::Cannot::Empty, message => /'Cannot pop from an empty Buf'/;
    fails-like { $empty.shift }, X::Cannot::Empty, message => /'Cannot shift from an empty Buf'/;
    my $one = Buf.new(1);
    fails-like { $one.splice(5) }, X::OutOfRange;
    fails-like { $empty[*-1] }, X::OutOfRange, message => /'Is: -1, should be in 0..-1'/;
    fails-like { Blob.new(1)[*-3] }, X::OutOfRange, message => /'Is: -2, should be in 0..0'/;
}

for <reverse join Capture> -> $method {
    throws-like { Buf."$method"() }, X::Parameter::InvalidConcreteness, "Buf.$method";
}

subtest 'sleep without a number' => {
    plan 3;
    lives-ok { sleep 'abc' }, 'text that is no number does not sleep';
    lives-ok { sleep NaN }, 'nor does NaN';
    throws-like { sleep-timer Failure.new('x') }, Exception, 'a Failure is thrown';
}

subtest 'a role that needs an argument has no methods of its own' => {
    plan 4;
    my role R[::T] { method m { T.^name } }
    throws-like { R.m }, X::Role::Parametric::NoSuchCandidate, 'R.m';
    throws-like { R.new }, X::Role::Parametric::NoSuchCandidate, 'R.new';
    is R[Int].m, 'Int', 'R[Int].m';
    my role D[::T = Str] { method m { T.^name } }
    is D.m, 'Str', 'a default is enough';
}

{
    my role R[::T] { }
    nok R[Int].DEFINITE, 'a parameterized role is a type object';
}

{
    my class A { }
    my role R is A { }
    is-deeply R.^parents(:all).List, (), 'a role has no parents';
}

{
    my class P { }
    throws-like { P++ }, Exception, message => /'(P:U)'/, 'P++ names P';
}
