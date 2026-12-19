use Test;

# Named parameters with a rename (`:tol(:$t)`) or a default that is an
# expression bind like any other parameter: the default is evaluated per call,
# in the routine's scope, after the parameters before it.

plan 15;

our $EPS = 1e-3;
sub rename-const($x, :tol(:$t) = 1e-15) { $t }
sub expr-default($x, :$t = 2 * $EPS) { $t }
sub rename-expr($x, :tol(:$t) = 2 * $EPS) { $t }
sub chained($x, :$a = $x + 1, :$b = $a * 10) { "$a $b" }
sub dies(:$t = die "boom") { $t }
sub typed(Int :$n = 1.5 + 0) { $n }
sub item-default($x, :$t = $x.abs) { $t.VAR.^name ~ " $t" }

is rename-const(1), 1e-15, 'a rename binds its constant default';
is rename-const(1, :tol(2)), 2, 'a rename takes its outer key';
is rename-const(1, :t(3)), 3, 'a rename takes its inner key';

is expr-default(1), 0.002, 'an expression default is evaluated';
{
    temp $EPS = 5;
    is expr-default(1), 10, 'an expression default is evaluated on each call';
}
is expr-default(1, :t(9)), 9, 'a supplied value wins over the default';

is rename-expr(1), 0.002, 'a rename with an expression default';
is rename-expr(1, :tol(7)), 7, 'a supplied rename skips its expression default';

is chained(1), '2 20', 'a default reads an earlier positional and named parameter';
is chained(1, :a(5)), '5 50', 'a default reads a supplied earlier named parameter';
is chained(1, :b(0)), '2 0', 'only the omitted parameter takes its default';

throws-like { dies() }, Exception, message => 'boom', 'a dying default throws from the call';
dies-ok { typed() }, 'a default of the wrong type fails the type check';
is typed(:n(4)), 4, 'a typed parameter with an expression default takes a value';

is item-default(-4), 'Scalar 4', 'a defaulted scalar parameter is itemized';
