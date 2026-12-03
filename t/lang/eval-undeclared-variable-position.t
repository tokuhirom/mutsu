use Test;

# #20012: an undeclared variable in an `EVAL`'d string is a compile-time
# error at the variable: its `X::Undeclared` has the line, the excerpt around
# `<HERE>` and the unit's file (joined onto `$*CWD`, as rakudo's parse-time
# errors name it), and `.gist` is the `===SORRY!===` report. Expectations are
# rakudo 2026.11's.

plan 11;

{
    try EVAL 'say "ran"; say $nope';
    my $e = $!;
    isa-ok $e, X::Undeclared, 'an undeclared variable';
    ok $e.is-compile-time, '... is a compile-time error';
    is $e.line, 1, '... on its line';
    is $e.pre, 'say "ran"; say ', '... with the text before it';
    is $e.post, '$nope', '... and from it on';
    is $e.filename, ~$*CWD.add($e.filename.IO.basename), '... in the unit, under $*CWD';
    ok $e.gist.starts-with("===SORRY!=== Error while compiling {$e.filename}\nVariable '\$nope' is not declared."),
        '... and its gist is the compile-time report';
    ok $e.gist.ends-with("at {$e.filename}:1\n------> say \"ran\"; say <HERE>\$nope"),
        '... with its position';
}

{
    try EVAL "say 1;\nsay \$zz + 1";
    my $e = $!;
    is $e.line, 2, 'a later line';
    is $e.post, '$zz + 1', '... excerpts its own line';
}

try EVAL 'say "ran"; say $nope';
nok $!.gist.contains('in block'), 'no run-time backtrace';
