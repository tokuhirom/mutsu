use v6;
use Test;

# ADR-19959 §2.1 (#20243, #20166): a declarative package composes when the
# parser closes it even when its declaration evaluates something, as long as
# that reads nothing of the unit: a typed attribute's seeded type object, a
# core constant default, a parameter's `where *.not`. A `BEGIN` after it may
# then name it at parse time. Every expectation is what rakudo prints.

plan 5;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

{
    my %r = run-code 'class F { has Bool $!b; has $.n = True; multi method m(Bool:D $x where *.not) { "f" }; multi method m(*@a) { "s" } }; BEGIN { say F.^name }; 1 +;';
    is %r<out>, "F\n", 'a BEGIN names it at parse time';
}

# Text::CSV's BEGIN-time alias of a multi method.
class Aliased {
    has Bool $!flag;
    multi method cn(Bool:D $b where *.not) { 'cleared' }
    multi method cn(*@c) { @c.elems }
}
BEGIN {
    my $r := Aliased.^find_method('cn');
    Aliased.^add_method('cn-alias', $r);
}
is Aliased.new.cn-alias(1, 2), 2, 'the alias dispatches to the slurpy candidate';
is Aliased.new.cn-alias(False), 'cleared', 'and to the where candidate';

class Defaults { has Bool $.b; has $.n = True; method get { $!n } }
ok Defaults.new.get, 'a core constant default';
is Defaults.new.b.raku, 'Bool', 'a typed attribute holds its type object';
