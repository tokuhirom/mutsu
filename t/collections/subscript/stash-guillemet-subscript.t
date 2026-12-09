use Test;

plan 6;

# `Foo::«...»` with a live interpolation is the stash `Foo::` subscripted by
# the quote-word list, as `Foo::{...}` is. It used to be a parse error
# ("identifier after '::'"); OEIS re-exports its keyword enum with
# `OEIS::«$key» = $value`.
module P { our $x = 1; }

my $k = 'foo';
P::«$k» = 42;
is P::.keys.sort.join(','), '$x,foo', 'assignment through P::«$k» adds the key';
is P::«$k», 42, 'P::«$k» reads it back';
is P::{'foo'}, 42, 'same entry as P::{...}';

my $n = '$x';
is P::«$n», 1, 'an interpolated sigiled name reads an our variable';

my ($a, $b) = <foo $x>;
is-deeply P::«$a $b», (42, 1), 'several words are a slice';

is P::«'$x'», 1, 'a constant spelling still works';
