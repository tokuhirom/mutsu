use Test;
# A pair in a variable is a positional argument, in the error of a failed
# dispatch too (#26019).

plan 10;

sub message(&code) { try code(); $! ?? "{$!.^name}: {$!.message.lines[0]}" !! "lived" }

my $p = (a => 1);

{
    proto b($) {*}
    multi b(Int $x) { 1 }
    multi b(Str $x) { 2 }
    my $expected = 'X::Multi::NoMatch: Cannot resolve caller b(Pair:D); none of these signatures matches:';
    is message({ b($p) }), $expected, 'a pair in a variable beside a proto';
    is message({ b((a => 1)) }), $expected, 'a pair in parentheses';
    is message({ b("a" => 1) }), $expected, 'a pair with a quoted key';
    my &f = &b;
    is message({ f($p) }), $expected, 'through a variable';
    throws-like { b(a => 1) }, Exception, message => /'Too few positionals passed; expected 1 argument but got 0'/,
        'a named argument is not counted';
}

{
    proto c($, $) {*}
    multi c(Int $x, $) { 1 }
    throws-like { c($p) }, Exception, message => /'expected 2 arguments but got 1'/, 'the pair counts';
}

{
    my class C { multi method b(Int $x) { 1 } }
    is message({ C.b($p) }),
        'X::Multi::NoMatch: Cannot resolve caller b(C:U: Pair:D); none of these signatures matches:',
        'a multi method';
    is message({ C.b(a => 2, $p) }),
        'X::Multi::NoMatch: Cannot resolve caller b(C:U: Pair:D, :a(Int)); none of these signatures matches:',
        'positional arguments come first';
    is message({ C.b($p, Nil) }),
        'X::Multi::NoMatch: Cannot resolve caller b(C:U: Pair:D, Nil:U); none of these signatures matches:',
        'Nil is not defined';
    is message({ C.b(:a) }),
        'X::Multi::NoMatch: Cannot resolve caller b(C:U: :a); none of these signatures matches:',
        'a flag is a named argument';
}
