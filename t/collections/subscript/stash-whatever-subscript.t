use Test;

# `Pkg::{*}` answers the value of every symbol in the stash (#22797).
# Each expectation is rakudo 2026.11's.

plan 6;

enum Letters ("a".."e");
is-deeply Letters::{*}.sort(*.value).map(*.key).List, <a b c d e>,
    'an enum stash lists its values';
is Letters::{*}.map(*.^name).unique.List, ('Letters',), 'each value is an enum value';

package P { our $x = 1; our sub f { } }
is P::{*}.elems, 2, 'a package stash lists every symbol';
my $s = P::;
is $s{*}.elems, 2, 'a stash held in a variable';
is-deeply P::{*}.grep(Int).List, (1,), 'the values themselves';

isa-ok OUR::{*}, List, '`OUR::{*}` is a List';
