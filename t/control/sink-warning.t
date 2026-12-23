use lib 'roast/packages/Test-Helpers/lib';
use Test;
use Test::Util;

plan 49;

# A pure value evaluated in sink (void) context warns.
is_run 'say "hi"; 42', { :0status, :out("hi\n"), :err(/"Useless use" .* 42/) },
    'bare constant integer in sink warns';
is_run '"foo"', { :0status, :err(/"Useless use" .* 'foo'/) },
    'bare string in sink warns';
is_run 'my $x; $x', { :0status, :err(/"Useless use" .* '$x'/) },
    'bare variable in sink warns';
is_run '1+2', { :0status, :err(/"Useless use" .* '1+2'/) },
    'bare operator expression in sink warns';
is_run 'foo => 42', { :0status, :err(/"Useless use" .* 'foo => 42'/) },
    'bare fatarrow in sink warns';

# A comma list distributes the sink to each element.
is_run '1;2', { :0status, :err(/"Useless use" .* "Useless use"/) },
    'statement list produces two sink warnings';
is_run '1,2', { :0status, :err(/"Useless use" .* "Useless use"/) },
    'comma list produces two sink warnings';

# Bare blocks stay in sink context.
is_run '{ 1,2 }', { :0status, :err(/"Useless use" .* "Useless use"/) },
    'bare block distributes sink to its statements';

# A source do block sinks its prefix in every expression position. Its final
# statement is also sunk when the do block itself is a discarded statement.
is_run 'do { 1; 2 }; say "x"', { :0status, :out("x\n"), :err(/"integer 2" .* "integer 1"/) },
    'a discarded do block sinks both statements';
is_run 'my $x = do { 1; 2 }; say $x', { :0status, :out("2\n"), :err(/"integer 1"/) },
    'a do block used as a value still sinks its prefix';
is_run 'sub f() { do { 1; 2 } }; say f()', { :0status, :out("2\n"), :err(/"integer 1"/) },
    'a do block in a routine still sinks its prefix';

# Statement modifiers suggest Nil.
is_run '1 while 0', { :0status, :err(/"Useless use" .* 'Nil'/) },
    'while modifier suggests Nil';
is_run '1 until 1', { :0status, :err(/"Useless use" .* 'Nil'/) },
    'until modifier suggests Nil';
is_run '"x" for 1,2', { :0status, :err(/"Useless use" .* 'Nil'/) },
    'for modifier suggests Nil';
is_run '1.0 given 1,2', { :0status, :err(/"Useless use" .* 'Nil'/) },
    'given modifier suggests Nil';

# Conditionals warn but do not suggest Nil.
is_run '5 if 1', { :0status, :err(/"Useless use"/) },
    'if modifier warns in sink';

# Side-effecting expressions never warn.
is_run 'sub f { 5 }; f()', { :0status, :err('') },
    'sub call with discarded value does not warn';
is_run 'my $y; $y = 10', { :0status, :err('') },
    'assignment in sink does not warn';
is_run 'say 1+2', { :0status, :out("3\n"), :err('') },
    'value consumed by say does not warn';

# A `gather` body is in sink context wherever the gather appears.
is_run 'my @x = gather 43', { :0status, :err(/"Useless use" .* 43/) },
    'gather body as initializer warns its useless statements';
is_run 'sub f { my @x = gather 43 }; f()', { :0status, :err(/"Useless use" .* 43/) },
    'gather body inside a sub warns';
# Every position is searched (typed AST visitor, ADR-0137) -- but a signature
# is not, matching rakudo.
is_run 'class C { has $.x = gather { 47; take 1 } }; C.new', { :0status, :err(/"Useless use" .* 47/) },
    'gather body in an attribute default warns';
is_run 'my %h = a => gather { 44; take 1 }; %h<a>[0]', { :0status, :err(/"Useless use" .* 44/) },
    'gather body in a pair value warns';
is_run 'sub f($x = gather { 42; take 1 }) { $x }; f()', { :0status, :err('') },
    'gather body in a parameter default does not warn';
is_run 'my @x = gather { take 1 }; say @x.elems', { :0status, :out("1\n"), :err('') },
    'gather body with only a take does not warn';

# A bare anonymous `$` is reported as "unnamed $ variable", not its internal name.
is_run '$; my $b;', { :0status, :err(/"Useless use of unnamed " '$' " variable"/) },
    'bare anonymous $ in sink warns as unnamed variable';

# Pure prefix operators on useless operands warn, naming the expression by
# its source text, as rakudo does.
is_run '-5', { :0status, :err(/"Useless use of -5 in sink context"/) },
    'prefix minus on constant in sink warns';
is_run '!5', { :0status, :err(/"Useless use of !5 in sink context"/) },
    'prefix bang on constant in sink warns';
is_run '?5', { :0status, :err(/"Useless use of ?5 in sink context"/) },
    'prefix question on constant in sink warns';
is_run 'my $x = 1; -$x', { :0status, :err(/'Useless use of -$x in sink context'/) },
    'prefix minus on variable in sink warns';

# A pure operator is useless in sink context whatever its operand does
# (rakudo reports it, #18973).
is_run 'sub f { 5 }; -f()', { :0status, :err(/'Useless use of -f() in sink context'/) },
    'prefix minus on sub call warns';

# A sink warning preserves the source format the user wrote (radix prefix,
# scientific notation, Unicode infinity), not the canonical stringification.
is_run '0xFF', { :0status, :err(/"Useless use" .* 'integer' .* '0xFF'/) },
    'sink warning keeps hex literal format';
is_run '0b1010', { :0status, :err(/"Useless use" .* 'integer' .* '0b1010'/) },
    'sink warning keeps binary literal format';
is_run '6.02e23', { :0status, :err(/"Useless use" .* 'number' .* '6.02e23'/) },
    'sink warning keeps scientific notation';
is_run '∞', { :0status, :err(/"Useless use" .* '∞'/) },
    'sink warning keeps Unicode infinity glyph';

# EVAL: the final statement is the EVAL's return value, not sink context,
# so only non-final statements warn.
is_run 'my $x = 3; say EVAL q[$x + 5]', { :0status, :out("8\n"), :err('') },
    'EVAL final expression is a value, not sink';
is_run 'say EVAL "43"', { :0status, :out("43\n"), :err('') },
    'single-statement EVAL does not warn';
is_run 'say EVAL q[42; 5 + 5]', { :0status, :out("10\n"), :err(/"Useless use" .* 42/) },
    'EVAL non-final statement still warns';

# `next()`/`last()`/`redo()` with an explicit empty argument list are call
# syntax for the same no-arg loop-control statement as the bare keyword, and
# must not leave behind a phantom `()` sink statement (#8610).
is_run 'for 1,2,3 -> $x { if $x == 2 { next(); }; say $x }',
    { :0status, :out("1\n3\n"), :err('') },
    'next() in sink does not warn';
is_run 'for 1,2,3 -> $x { if $x == 2 { last(); }; say $x }',
    { :0status, :out("1\n"), :err('') },
    'last() in sink does not warn';
is_run 'my $n = 0; for 1,2 -> $x { $n++; if $x == 1 && $n < 3 { redo(); }; say $x }',
    { :0status, :out("1\n2\n"), :err('') },
    'redo() in sink does not warn';

# Double statement modifier ejects with X::Syntax::Confused carrying pre/post.
throws-like 'say 1 if 2 if 3 { say 3 }', X::Syntax::Confused,
    reason => { m/'Missing semicolon'/ },
    pre    => { m/'1 if 2'/ },
    post   => { m/'3 { say 3 }'/ };

# A pure operator over a side-effecting operand is still a useless value in
# sink context (#18973); its own parentheses or a routine's last statement
# (its return value) are not.
is_run 'sub f {1}; f() + 1; say 1', { :0status, :out("1\n"), :err(/'Useless use of f() + 1 in sink context'/) },
    'an infix over a call warns, naming the source';
is_run 'sub f {1}; !f()', { :0status, :err(/'Useless use of !f() in sink context'/) },
    'a prefix negation of a call warns';
is_run 'my $x = 1; $x.abs + 1', { :0status, :err(/'Useless use of $x.abs + 1 in sink context'/) },
    'an infix over a method call warns';
is_run 'sub f {1}; f() + 1, 2', { :0status, :err(/'Useless use of f() + 1 in sink context'/) },
    'an element of a sunk list warns too';
is_run 'sub f {1}; for ^1 { f() + 1 }', { :0status, :err(/'Useless use of f() + 1 in sink context'/) },
    'in a loop body';
is_run 'sub f {1}; (f() + 1)', { :0status, :err('') },
    'its own parentheses keep it quiet';
is_run 'sub f {1}; sub g { f() + 1 }; g()', { :0status, :err('') },
    'a routine\'s last statement is its return value';
