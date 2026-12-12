use Test;

# A `$` name `:=`-bound to a container that is not a Scalar keeps that fact
# on its own binding (ADR-0097 §18, #21147): `@a = $bound` flattens and
# `.VAR` reflects the container, across frames, captures and rebinds.
# Every expected value is rakudo's.

plan 32;

my @src = 1, 2, 3;
my %h = a => 1, b => 2;
class It does Iterable { method iterator { (7, 8).iterator } }

sub elems-of(\v) { my @a = v; @a.elems }

# Each bound kind flattens; the assigned twin stays one item.
{ my $x := set(1, 2);      my @a = $x; is @a.elems, 2, 'bound Set flattens' }
{ my $x := bag(1, 2);      my @a = $x; is @a.elems, 2, 'bound Bag flattens' }
{ my $x := 1..4;           my @a = $x; is @a.elems, 4, 'bound Range flattens' }
{ my $x := (1..3).map(*+1); my @a = $x; is @a.elems, 3, 'bound Seq flattens' }
{ my $x := It.new;         my @a = $x; is @a.elems, 2, 'bound iterable instance flattens' }
{ my $x := (1, 2, 3);      my @a = $x; is @a.elems, 3, 'bound List flattens' }
{ my $x := @src;           my @a = $x; is @a.elems, 3, 'bound Array flattens' }
{ my $x := %h;             my @a = $x; is @a.elems, 2, 'bound Hash flattens' }
{ my $x = set(1, 2);       my @a = $x; is @a.elems, 1, 'assigned Set stays one item' }
{ my $x = 1..4;            my @a = $x; is @a.elems, 1, 'assigned Range stays one item' }
{ my $x = It.new;          my @a = $x; is @a.elems, 1, 'assigned iterable instance stays one item' }

# The same slot changes binding kind within a frame and across calls.
{
    my $x = 1..4; my @b = $x; $x := 1..4; my @a = $x;
    is "{@b.elems} {@a.elems}", '1 4', 'a rebind within one frame flattens from then on';
}
{
    sub f($bind) { my $v; if $bind { $v := 1..3 } else { $v = 1..3 }; my @o = $v; @o.elems }
    is "{f(True)} {f(False)} {f(True)}", '3 1 3', 'one slot, bound on one call and assigned on the next';
}
{
    my $s = '';
    for ^3 -> $i { my $v; if $i %% 2 { $v := 1..2 } else { $v = 1..2 }; my @o = $v; $s ~= @o.elems }
    is $s, '212', 'a loop redeclaration starts from a fresh binding';
}

# Captured by a closure or a named sub.
{ my $x := 1..4;        my $f = { my @a = $x; @a.elems }; is $f(), 4, 'a closure reads the bound Range' }
{ my $x := set(1, 2, 3); sub g { my @a = $x; @a.elems }; is g(), 3, 'a named sub reads the bound Set' }
{ my $x := (1..3).map(*+1); sub g { my @a = $x; @a.elems }; is g(), 3, 'a named sub reads the bound Seq' }
{ my $x := It.new;      sub g { my @a = $x; @a.elems }; is g(), 2, 'a named sub reads the bound instance' }
{ my $x = 1..3;         sub g { my @a = $x; @a.elems }; is g(), 1, 'a named sub reads the assigned Range' }
{
    my $x = 1..3; sub g { my @a = $x; @a.elems }; my $r = g(); $x := 1..3;
    is "$r {g()}", '1 3', 'a captured lexical rebound after the capture flattens';
}
{
    my $x := (1, 2); sub g { my @a = $x; @a.elems }; my $r = g(); $x := $(1, 2, 3);
    is "$r {g()}", '2 1', 'a captured lexical rebound to an itemized List stays one item';
}
{
    my $x = 1..3; sub g { $x := 1..5 }; g(); my @a = $x;
    is @a.elems, 5, 'a rebind made inside a named sub is seen by the declaring frame';
}

# Slot-less and expression-position binds.
{ (my $p := (1, 2));     my @a = $p; is @a.elems, 2, 'an expression-position bind flattens' }
{ (my $p := set(1, 2));  my @a = $p; is @a.elems, 2, 'an expression-position Set bind flattens' }
{
    my $p = 5;
    my $g = { (my $p := (1, 2)); my @a = $p; @a.elems };
    is $g(), 2, 'an inner bind shadowing an outer same-named scalar flattens';
}
{ our $ox := 1..3; my @a = $ox; is @a.elems, 3, 'an our-scoped bind flattens' }

# .VAR reflects the container, not a Scalar.
{ my $x := set(1, 2); is $x.VAR.^name, 'Set', '.VAR of a bound Set' }
{ my $x := 1..2;      is $x.VAR.^name, 'Range', '.VAR of a bound Range' }
{ my $x = 1..2;       is $x.VAR.^name, 'Scalar', '.VAR of an assigned Range' }
{ my $x := @src; sub g { $x.VAR.^name }; is g(), 'Array', '.VAR of a captured bound Array' }

# Readonly: there is no Scalar to assign into.
throws-like { my $x := set(1, 2); $x = 5 }, Exception, 'a bound Set refuses assignment';

# The bound value passes through unchanged as an argument.
{ my $x := 1..3; is elems-of($x), 3, 'a bound Range passed raw flattens' }
