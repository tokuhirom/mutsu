use Test;

# Differences from rakudo that RakuLaws found in signatures (#23522).

plan 34;

{
    sub f($q1, $q2, +@s) { }
    is &f.arity, 2, 'a single-argument slurpy is not a required positional';
    is &f.count, Inf, '... and takes any number of them';
    ok \(1, 2, 3) ~~ &f.signature, '... so a longer capture matches';
}

{
    sub f(Inf) { 5 }
    is f(Inf), 5, 'an Inf parameter takes Inf';
    dies-ok { f(-Inf) }, '... and not -Inf';
    sub p(π) { }
    is &p.signature.params[0].type.^name, 'Num', 'a π parameter has the type of its value';
    my constant K = 5;
    sub k(K) { 'five' }
    is &k.signature.params[0].type.^name, 'Int', 'so has one that names a constant';
    is k(5), 'five', '... which takes the value';
    my constant S = 'a';
    multi g(S) { 1 }
    multi g($) { 2 }
    is (g('a'), g('b')), (1, 2), 'a constant tells candidates apart';
    enum <pi tau>;
    multi e(pi) { 1 }
    multi e(tau) { 2 }
    is (e(pi), e(tau)), (1, 2), 'an enum value of the same name wins over the core constant';
}

{
    multi qs([]) { () }
    multi qs([$p, *@r]) { flat qs(@r.grep(* < $p)), $p, qs(@r.grep(* >= $p)) }
    is qs([3, 1, 2]), (1, 2, 3), 'an unread .grep is unpacked by its elements';
    multi q([$p, *@r]) { "$p|{@r}" }
    multi q([]) { 'e' }
    is q((1, 2).map(* + 1)), '2|3', 'so is an unread .map';
    is q((1, 2).grep(* > 5)), 'e', '... and an empty one is empty';
    sub none([]) { 'e' }
    is none([]), 'e', '[] takes an empty list';
    throws-like { none((1, 2)) }, X::AdHoc, '... and no other',
        message => /'Too many positionals' .* '0 arguments but got 2 in sub-signature'/;
    sub two([$a, $b?]) { }
    throws-like { two((1, 2, 3)) }, X::AdHoc, 'the count is in the message',
        message => /'expected 1 or 2 arguments but got 3 in sub-signature'/;
}

{
    my &b = { $:a + $:b };
    is b(a => 1, b => 2), 3, 'named placeholders bind';
    throws-like { b(a => 1) }, X::AdHoc, 'a named placeholder is required',
        message => /"Required named parameter 'b' not passed"/;
    throws-like { b() }, X::AdHoc, '... also with no argument at all',
        message => /"Required named parameter 'a' not passed"/;
}

{
    sub f(int $x is rw) { $x = 5 }
    my int $z;
    f($z);
    is $z, 5, 'a native variable binds to a native rw parameter';
    dies-ok { f(my int $y = 2) }, '... and the value of its initialization does not';
    sub g($x) { $x }
    is g(my int $y = 2), 2, '... though a read-only parameter takes it';
}

nok { 5 }.isa(Sub), 'a block is no Sub';
nok (-> { 5 }).isa(Routine), 'nor is a pointy block a Routine';
ok { 5 }.isa(Block), 'a block is a Block';
ok { 5 }.isa(Code), '... and Code';
ok (sub { 5 }).isa(Sub), 'a sub is a Sub';

{
    { our sub leftover-q2 { 6 } }
    is (our &leftover-q2)(), 6, 'our &name in an expression is the routine of the package';
    is (our &leftover-none).^name, 'Callable', '... and Callable when there is none';
}

{
    my $s = :(Int $a where { 1 });
    ok $s ~~ $s, 'a signature with a where clause matches itself';
    nok $s ~~ :(Int $a where { 1 }), '... and not an equal one';
}

is (1 .. Inf).Capture<max>, Inf, 'the capture of an endless range has its end';
ok (1 .. Inf).Capture<infinite>, '... and says that it is infinite';
nok (0 ..^ 5).Capture<infinite>, '... which a finite one is not';
