use Test;

# A compile error inside the condition of a control statement is reported as
# it is anywhere else, not as a "Confused" at the keyword.

plan 13;

for 'if', 'unless', 'while', 'until', 'given', 'for', 'when' -> $keyword {
    throws-like $keyword ~ ' "a" ~~ /a{1}/ { 1 }', X::Obsolete,
        "a refused quantifier in the condition of $keyword";
}

throws-like 'if "\d" { 1 }', X::Backslash::UnrecognizedSequence,
    'an unknown escape in a condition', sequence => 'd';
throws-like 'if ("a" ~~ /a{1}/) { 1 }', X::Obsolete, 'in parentheses';
throws-like 'if 0 { } elsif "a" ~~ /a{1}/ { 1 }', X::Obsolete, 'in an elsif';
throws-like 'if 1 and "a" ~~ /a{1}/ { 1 }', X::Obsolete, 'after an operator';

# The second reading of a condition still wins where it is one.
my ($x, @l);
if $x = 5 { is $x, 5, 'an assignment as the condition' }
if @l = 1, 2 { is @l.elems, 2, 'a list assignment as the condition' }
