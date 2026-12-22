use v6;
use Test;

# The forward declaration of a class in EVAL does not evaluate its
# attributes' trait arguments before the statements ahead of the class have
# run: a constant they read has its value, and no uninitialized-value
# warning comes from that earlier pass (#23027).

plan 4;

my $warnings = 0;
{
    CONTROL { when CX::Warn { $warnings++; .resume } }
    is EVAL('constant C = "e"; class H2 { has $.a is default("x {C}") }; H2.new.a'), 'x e',
        'an is default argument reading an earlier constant sees its value';
    is EVAL('constant D = "d"; class H3 { has $.a is required("x {D}") }; try H3.new; $!.message.lines[0]'),
        q[The attribute '$!a' is required because x d,],
        'an is required reason reading an earlier constant sees its value';
    is EVAL('constant E = 7; class H4 { has $.a is default(E + 1) }; H4.new.a'), 8,
        'an expression over the constant too';
}
is $warnings, 0, 'and no uninitialized-value warning comes from an earlier pass';
