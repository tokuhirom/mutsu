use Test;

# A `my` declaration in a hot loop body that the JIT compiles runs its
# `SetVarDynamic` through the `set_var_dynamic_step` shim; each iteration's
# declaration must still be a fresh binding.

plan 6;

class Tracked { has $.id }

# Each iteration's closure captures its own `$x` (#9537).
my @closures;
for 1..300 -> $i {
    my $x = $i;
    @closures.push(-> { $x });
}
is @closures[0](), 1, 'the first closure keeps its own binding';
is @closures[299](), 300, 'and the last keeps its own';
is @closures.map({ $_() }).sum, (1..300).sum, 'every closure saw its iteration';

# A declaration without an initializer starts from the type object.
my $fresh = 0;
for 1..300 -> $i {
    my $y;
    $fresh++ unless $y.defined;
    $y = $i;
}
is $fresh, 300, 'a re-declared variable starts undefined every iteration';

# Each iteration's declaration holds that iteration's object.
my @ids;
for 1..300 -> $i {
    my $t = Tracked.new(id => $i);
    @ids.push($t.id);
}
is-deeply @ids, [1..300], 'every iteration binds its own object';

# A readonly outer binding of the same name does not leak in.
sub reads(\v) {
    my $ok = 0;
    for 1..300 -> $i {
        my $v = $i;
        $v++;
        $ok++ if $v == $i + 1;
    }
    $ok
}
is reads(5), 300, 'a re-declared variable is writable whatever its outer namesake';
