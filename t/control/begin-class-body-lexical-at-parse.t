use Test;

# A class whose body declares plain `my` variables composes when the parser
# closes it (ADR-19959 §2.2): a parse-time BEGIN reaches the class and sees
# each body lexical in its static state, and the initializer runs when the
# unit reaches the declaration. Each expectation was checked against rakudo.

plan 10;

my $seen;
class Counter {
    my $count = 10;
    method next { $count++ }
    method count { $count }
}
BEGIN $seen = Counter.count.raku;
is $seen, 'Any', 'a BEGIN sees a body lexical in its static state';
is Counter.count, 10, 'the initializer ran where the declaration stands';
Counter.next;
Counter.next;
is Counter.count, 12, 'a method keeps writing the same lexical';

my @l;
class D {
    my @a = 1, 2;
    method a { @a }
}
BEGIN @l.push(D.a.elems);
is-deeply @l, [0], 'an array lexical is empty at BEGIN time';
is-deeply D.a, [1, 2], 'and holds its initializer at run time';

class H {
    my %h = a => 1;
    method h { %h }
}
is-deeply H.h, {a => 1}, 'a hash lexical';

class Late {
    my $v = 'init';
    method v { $v }
}
is Late.v, 'init', 'no BEGIN reached the class';

class Twice {
    my $n = 0;
    method bump { ++$n }
}
is (Twice.bump, Twice.bump), (1, 2), 'the lexical is one container';

# Nothing is kept in the BEGIN-time prologue, which `MUTSU_TRACE=begin`
# would name.
my $code = q:to/CODE/;
    my $s;
    class C { my $c = 10; method c { $c } }
    BEGIN $s = C.c.raku;
    say $s, ' ', C.c;
    CODE
my $proc = run $*EXECUTABLE, '-e', $code, :out, :err, :env(%*ENV, MUTSU_TRACE => 'begin');
is $proc.out.slurp(:close), "Any 10\n", 'the BEGIN ran at parse time';
nok $proc.err.slurp(:close).contains('kept in the prologue'), 'no BEGIN is reported kept';

# vim: expandtab shiftwidth=4
