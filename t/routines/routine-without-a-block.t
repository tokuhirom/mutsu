use Test;

# What rakudo says about a routine whose block is missing (#24620).

sub refused(Str $code, Str $message, Str $pre?, Int :$line) {
    my $error;
    { EVAL $code; CATCH { default { $error = $_ } } }
    $error = $error.panic // $error.sorrows[0] if $error ~~ X::Comp::Group;
    my $what = $code.subst("\n", '␤', :g);
    is $error.?message.?lines.?head, $message, "'$what'";
    is $error.pre.lines.tail, $pre, '... its place' with $pre;
    is $error.line, $line, '... its line' with $line;
}

constant BLOCK = 'Missing block';
constant NO-UNIT = 'A unit-scoped sub definition is not allowed except on a MAIN sub;';

for 'sub f', 'sub f($x)', 'my sub f($x)', 'our sub f', 'multi sub f($x)', 'only sub f($x)',
    'sub f($x) is rw', 'sub f($x --> Int)', 'sub infix:<foo>($a, $b)', 'multi f($x)',
    'method f()', 'submethod f()', 'proto f($x)', 'proto sub f(|)', 'my $x = sub ($a)',
    'my $x = method ($a)', 'my $x = sub', 'class A { method f() }', 'class A { method f; }',
    'class A { proto method f(|) }', '(sub f($x))' -> $code {
    refused $code, BLOCK;
}

refused 'sub f($x) 5', BLOCK, 'sub f($x)';
refused 'sub ($x) + 1', BLOCK, 'sub ($x)';
refused 'sub f($x) --> Int { 1 }', BLOCK, 'sub f($x)';
refused 'class A { method f(); 1 }', BLOCK, 'class A { method f()';
refused 'class A { method f() }', BLOCK, 'class A { method f() ';
refused 'proto method f($x);', BLOCK, 'proto method f($x)';
refused 'proto token t;', 'Malformed token', 'proto token ';

for 'sub f;', 'sub f($x);', 'proto f($x);', 'proto sub f(|);', 'my $x = sub f($a);' -> $code {
    refused $code, NO-UNIT, $code;
}

# The line the parser got to, and the end of the header.
refused "sub f(\$x)\nsay 1;", BLOCK, 'sub f($x)', line => 2;
refused "sub f\n\n\nsay 1;", BLOCK, 'sub f', line => 4;
refused "method f()\nsub g(\$x)\n", BLOCK, 'method f()', line => 2;
refused "if 1\nsay 2", BLOCK, 'if 1', line => 2;
refused "class A\nsay 1", 'Unable to parse class definition', 'class A', line => 2;

# What looks like it but has its block.
is EVAL('grammar G { multi token t { a } }; so G.parse("a", :rule<t>)'), True, 'multi token';
is EVAL('my class C { only method m() { 7 } }; C.m'), 7, 'only method';
is EVAL("sub f(\$x)\n\{ \$x \}\nf(3)"), 3, 'the block on the next line';
is EVAL('sub method(*@a) { +@a }; method(1, 2)'), 2, 'a routine named method';

done-testing;
