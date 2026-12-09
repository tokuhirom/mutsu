use v6;
use Test;

# ADR-20414: a nested BEGIN that reaches an array or hash typed by a class the
# parse composed (`my class K { }; my K @a`, or a unit class) runs at parse
# time, starting from its typed container. Every expectation is what rakudo
# prints.

plan 8;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

# A syntax error after it: its output precedes the error only if it ran at
# parse time.
is run-code('{ my class K { }; my K @a; BEGIN say @a.of.^name; 1 +; }'), "K\n",
    'a BEGIN reaching an array typed by a lexical class runs at parse time';

sub typed-array { my class K { }; my K @a; BEGIN @a.push(K.new); @a.elems }
is typed-array(), 1, 'what the BEGIN pushes is what the scope starts from';
is typed-array(), 1, 'on every call';

sub checked { my class K { }; my K @a; BEGIN { try @a.push(42) }; @a.elems }
is checked(), 0, 'the BEGIN-time array checks its element type';

class G { }
{
    my G %h;
    BEGIN %h<a> = G.new;
    is %h<a>.^name, 'G', 'a hash typed by a unit class';
    throws-like { %h<b> = 1 }, X::TypeCheck::Assignment, 'keeps its constraint';
}
{
    my G @g;
    BEGIN @g.push(G.new);
    is @g.elems, 1, 'an array typed by a unit class';
    is @g.of.^name, 'G', 'of its type';
}
