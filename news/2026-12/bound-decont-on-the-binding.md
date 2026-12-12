# A `:=`-bound non-Scalar binding is recorded on the binding itself

A `$` variable bound to a container that is not a Scalar (`my $x := @a`,
`:= (1, 2, 3)`, `:= 1..3`, `:= set(1, 2)`, a Seq, an iterable instance) has
no Scalar of its own: `my @a = $x` flattens it and `$x.VAR.^name` names the
container. mutsu used to record this as a `__mutsu_bound_decont::<name>` key
in the frame env, kept in step by every store to the name, guarded by a
program-wide latch and a per-name bitset.

The fact now lives on the binding's own word, a new `ContainerRef` flavour
(ADR-0097 §19, #21147). It travels with the slot through captures, frame
snapshots and env mirrors, and any later store replaces it, so there is
nothing to clear. Readers look through the binding cell a rebound captured
lexical sits behind. As a side effect a rebind made inside a named sub is
now seen by the declaring frame (`my $x = 1..3; sub g { $x := 1..5 }; g();
my @a = $x` gives 5 elements, as in rakudo).
