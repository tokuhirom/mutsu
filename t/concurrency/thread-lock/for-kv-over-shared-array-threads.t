use Test;

# `for @a.kv` asks for the Array's length before and after it runs, while
# other threads restructure the Array under its lock. Unsynchronized
# concurrent mutation has no defined answer in Raku, so this pins mutsu's
# guarantee, not a Raku one: every round finishes, with no internal error.

plan 1;

sub count-pairs($a) { my $n = 0; for $a.kv -> $i, $x { $n++ }; $n }

for ^30 {
    my @a = ^20;
    await (^6).map: -> $i {
        start {
            for ^300 -> $k {
                if $i == 1    { @a.push($k); @a.pop }
                elsif $i == 2 { @a.unshift($k); @a.shift }
                elsif $i == 3 { @a.append(1, 2); @a.splice(0, 2) }
                else          { count-pairs(@a) }
            }
        }
    }
}
pass 'readers and writers on six threads finish';
