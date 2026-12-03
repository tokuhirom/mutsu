use Test;

# #19994: a compile-time error caught from `EVAL` gists as rakudo's `X::Comp`
# does: the `===SORRY!=== Error while compiling FILE` heading, the message,
# `at FILE:LINE` and the excerpt around `<HERE>`. A CHECK-time error names the
# unit as `EVAL_N`; a parse error names it joined onto `$*CWD`. Expectations
# are rakudo 2026.11's.

plan 16;

{
    try EVAL q[sub f(Int $x) {}; f("hi")];
    my $e = $!;
    ok $e ~~ X::Comp, 'a refuted call is an X::Comp';
    ok $e.is-compile-time, '... raised at compile time';
    like $e.filename, /^ 'EVAL_' \d+ $/, '... in the EVAL unit';
    is $e.pre, 'sub f(Int $x) {}; ', '... with the text before the call';
    is $e.post, 'f("hi")', '... and from the call on';
    is $e.gist,
        "===SORRY!=== Error while compiling {$e.filename}\n"
        ~ "Calling f(Str) will never work with declared signature (Int \$x)\n"
        ~ "at {$e.filename}:1\n"
        ~ "------> sub f(Int \$x) \{\}; <HERE>f(\"hi\")",
        'its gist is the compile-time report';
}

{
    try EVAL "my \$a;\n\n  sub g(Int \$x) \{\}; my \$long-name-here = 42; my \$another = 7; g('a');\nsay 2";
    my $e = $!;
    is $e.line, 3, 'a refutation on a later line reports it';
    is $e.pre, ' $long-name-here = 42; my $another = 7; ',
        '... with at most 40 characters before the call';
    ok $e.gist.ends-with("at {$e.filename}:3\n------>  \$long-name-here = 42; my \$another = 7; <HERE>g('a');"),
        '... in its gist';
}

{
    try EVAL q[my $x = 1; foo()];
    my $e = $!;
    isa-ok $e, X::Undeclared::Symbols, 'an undeclared routine';
    like $e.filename, /^ 'EVAL_' \d+ $/, '... names the EVAL unit';
    ok $e.gist.starts-with("===SORRY!=== Error while compiling {$e.filename}\nUndeclared routine:\n    foo used at line 1"),
        '... and its gist is the heading and the report';
    nok $e.gist.contains('in block'), '... with no backtrace';
}

{
    try EVAL q[1 +];
    my $e = $!;
    is $e.filename, ~$*CWD.add($e.filename.IO.basename), 'a parse error names the unit under $*CWD';
    is $e.post, '<EOL>', '... marks an empty side';
    is $e.gist,
        "===SORRY!=== Error while compiling {$e.filename}\n"
        ~ "Missing required term after infix\n"
        ~ "at {$e.filename}:1\n"
        ~ "------> 1 +<HERE><EOL>",
        '... and gists as the compile-time report';
}
