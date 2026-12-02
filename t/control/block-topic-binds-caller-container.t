use Test;

# A bare block binds its implicit `$_` raw to its argument (#17134): calling
# `{ $_ }` on a routine's local variable hands back that variable's own
# container, whatever ran before. Every expected value was checked against
# rakudo.

plan 8;

{
    sub f() {
        my $a = 1;
        my $b = 1;
        my &id = { $_ };
        (id($a) =:= $a, id($a) =:= $b, id($a) =:= id($b), id($a) =:= id($a))
    }
    is-deeply f(), (True, False, False, True), 'a routine local: identity of { $_ }($var)';
}

{
    sub f() { my $x = 1; my &id = { $_ }; id($x).VAR.^name }
    is f(), 'Scalar', 'the returned container is the variable\'s Scalar';
}

{
    sub f() { my $y = 1; my &set = { $_ = 9 }; set($y); $y }
    is f(), 9, 'a write to $_ writes the caller variable';
}

{
    sub f() { my $y = 1; my &id = { $_ }; id($y) = 5; $y }
    is f(), 5, 'an assignment to the returned container writes the caller variable';
}

{
    sub f() {
        my $z = 1;
        my &id = { $_ };
        my $first = id($z) =:= $z;
        $z = 2;
        ($first, id($z) =:= $z, id($z))
    }
    is-deeply f(), (True, True, 2), 'identity does not depend on earlier calls';
}

{
    sub f() { my Int $t = 1; my &set = { $_ = 'x' }; set($t) }
    throws-like { f() }, X::TypeCheck::Assignment, 'the caller variable keeps its type constraint';
}

{
    sub f() { my &id = { $_ }; id(42).VAR.^name }
    is f(), 'Int', 'a bare value argument has no container';
}

{
    sub f() { my $w = 1; my &id = { $_ }; await start { id($w) = 7 }; $w }
    is f(), 7, 'a write through the returned container from another thread';
}
