use v6;
use Test;

# `my @x is C` as an argument or another operand starts with an empty C, as
# the statement does (#24343).

plan 8;

class Stack does Positional does Iterable {
    has @.values;
    method push(\value) { @!values.push(value); self }
    method elems { @!values.elems }
    method iterator { @!values.iterator }
    method AT-POS($i) { @!values[$i] }
}

sub name($x, $) { $x.^name }

is name((my @a is Stack), 'x'), 'Stack', 'as an argument';
@a.push: 3;
is @a.elems, 1, '... the variable holds the object';
is @a[0], 3, '... which answers for its elements';
is (my @b is Stack).elems, 0, 'as an invocant';
ok (my @c is Stack), 'as a condition: an object without `Bool` is true';
is do { my @d is Stack }.^name, 'Stack', 'as the value of a block';

class Table does Associative {
    has %.values;
    method AT-KEY($k) { %!values{$k} }
    method elems { %!values.elems }
}

is name((my %h is Table), 'x'), 'Table', 'a hash as an argument';
is name((my @l is List = 1, 2), 'x'), 'List', 'with an initializer';
