use Test;

# rakudo 2026.11 is the reference (#23143).

plan 21;

sub refuses($code, $type, $message, $desc) {
    try EVAL $code;
    my $error = $!;
    ok $error.defined && $error.^name.starts-with($type) && $error.message.contains($message), $desc
        or diag $error.defined ?? "{$error.^name}: {$error.message}" !! 'no error';
}

# --- `+$v`: the single-argument quantifier takes an `@` or a sigilless name
{
    for 'sub f(+$v) { }', 'sub f(+$) { }', '-> +$v { }', 'class PlusM { method m(+$v) { } }',
        'my $s = :(+$x)', 'for 1, 2 -> +$x { }' -> $code {
        refuses $code, 'X::AdHoc', "Parameter + quantifier not applicable to sigil '\$'", $code;
    }
    refuses 'sub f(+%v) { }', 'X::AdHoc', "not applicable to sigil '%'", '+%v';
    refuses 'sub f(+&v) { }', 'X::AdHoc', "not applicable to sigil '&'", '+&v';
    is (sub (+@v) { @v.elems })(1, 2), 2, '`+@v` is a parameter';
    is (sub (+v) { v.elems })(1, 2), 2, 'and so is `+v`';
    is (sub (+[$a, $b]) { "$a$b" })(1, 2), '12', 'and `+[$a, $b]`';
}

# --- Parameter.sigil
{
    sub sigil(&code) { &code.signature.params[0].sigil }
    is sigil(sub (\x) { }), '\\', 'a sigilless parameter';
    is sigil(sub (Int \x) { }), '\\', 'a typed one';
    is sigil(sub (+x) { }), '\\', 'a `+x`';
    is sigil(sub (|c) { }), '|', 'a capture';
    is sigil(sub (|) { }), '|', 'an anonymous capture';
    is sigil(sub (\) { }), '$', 'an anonymous `\\`';
    is sigil(sub ($x) { }), '$', 'a scalar';
    is sigil(sub (@x) { }), '@', 'an array';
    is sigil(sub (&x) { }), '&', 'a callable';
    is sigil(sub (Int) { }), '$', 'a bare type';
}
