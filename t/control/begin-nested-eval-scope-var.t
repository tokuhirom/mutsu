use Test;

plan 9;

# A BEGIN nested in a routine reaches the routine's parameters, as it reaches
# its `my` variables: a parameter holds its type object at BEGIN time (an
# array or hash one an empty container of its type), and what the BEGIN
# writes to it is not kept, since the call binds it. A literal EVAL in such
# a BEGIN reaches both too (#20166, ADR-20414 A2). Each now runs at parse
# time instead of in the BEGIN-time prologue; the values are rakudo's.

my ($plain, $typed, $array, $hash, $code, $named, $eval, $kept);

sub plain($p) { BEGIN $plain = $p.raku; $p }
is $plain ~ ' ' ~ plain(1), 'Any 1', 'an untyped parameter holds Any';

sub typed(Int $p) { BEGIN $typed = $p.raku; $p }
is $typed ~ ' ' ~ typed(2), 'Int 2', 'a typed parameter holds its type object';

sub array(Int @a, @b) { BEGIN $array = @a.raku ~ ' ' ~ @b.raku; @a.elems }
is $array, 'Array[Int].new() []', 'an array parameter holds an empty array of its type';

sub hash(%h, *%o) { BEGIN $hash = %h.raku ~ %o.raku; %h.elems }
is $hash, '{}{}', 'a hash parameter holds an empty hash';

sub code(&cb) { BEGIN $code = &cb.raku; cb() }
is $code ~ ' ' ~ code({ 42 }), 'Callable 42', 'a code parameter holds Callable';

sub named(Str :$n = 'd') { BEGIN $named = $n.raku; $n }
is $named ~ ' ' ~ named() ~ named(:n<x>), 'Str dx', 'a named parameter with a default';

sub evals($p) {
    my $x = 1;
    sub helper { $x }
    BEGIN $eval = EVAL q[(helper(), $p, $x).map(*.raku).join(',')];
}
is $eval, 'Any,Any,Any', 'EVAL text reaching a parameter and a variable of the scope';

sub writes($p is copy) { BEGIN $p = 5; $p }
is writes(3), 3, 'what a BEGIN writes to a parameter is not kept';

sub reads-after($p) { BEGIN { $p = 7 if False; $kept = $p.raku }; $p }
is $kept ~ ' ' ~ reads-after(9), 'Any 9', 'the call binds the parameter after the BEGIN ran';
