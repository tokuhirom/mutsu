use Test;

# #19957: incomplete input raises the error classes rakudo does, which a REPL
# (REPL::LaTeX's `is-incomplete`) reads to decide whether to wait for more
# lines. Checked against rakudo.

plan 8;

sub err(Str $code) {
    try EVAL $code;
    $!
}

my $e = err(q[say "unclosed string]);
isa-ok $e, X::Comp::FailGoal, 'a " string running to the end is a FailGoal';
like $e.message, /"couldn't find final"/, '... with its message';

$e = err("say q:to/END/;");
isa-ok $e, X::Comp::AdHoc, 'a heredoc without its terminator line';
is $e.message, 'Ending delimiter END not found', '... names the delimiter';

$e = err("say q:to/END/;\nsome text\n");
is $e.message, 'Ending delimiter END not found', '... also with a body but no terminator';

$e = err(q[say "a { inside string" }"]);
isa-ok $e, X::Syntax::Confused, 'a closure that fails inside a string reports its own error';
like $e.message, /'Two terms in a row'/, '... "Two terms in a row"';

is EVAL(q[my $x = 3; "a { $x + 1 } b"]), 'a 4 b', 'a well-formed closure still interpolates';
