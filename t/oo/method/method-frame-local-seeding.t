use Test;

# A method's own `my` starts fresh whatever its caller holds under the same
# name, and its parameters stay visible to by-name lookups in its body.

plan 6;

class K {
    method fresh($a) { my $t; $t //= $a; $t }
    method destructure($a, $b) {
        return $b unless $a;
        my ($top, $rest) = $a > $b ?? ($a, $b) !! ($b, $a);
        "$top/$rest"
    }
    method named-too($a, :$scale = 1) { my $r = $a * $scale; $r }
    method by-name($a) { my $x = 3; EVAL '$a + $x' }
    method dyn($a) { my $*D = $a; self.read-d }
    method read-d { $*D }
}
my $k = K.new;

my $t = 'caller';
is (^3).map({ $k.fresh($_) }).join(','), '0,1,2', 'a declared local ignores a caller variable of the same name';
my ($top, $rest) = <x y>;
is (^3).map({ $k.destructure($_, 1) }).join(','), '1,1/1,2/1', 'a destructuring declaration';
is ($top, $rest).join, 'xy', 'the caller variables are untouched';
is (^3).map({ $k.named-too($_, :scale(2)) }).join(','), '0,2,4', 'a named parameter next to a positional one';
is (^3).map({ $k.by-name($_) }).join(','), '3,4,5', 'parameters and locals seen by EVAL';
is (^3).map({ $k.dyn($_) }).join(','), '0,1,2', 'a dynamic declaration seen by a callee';
