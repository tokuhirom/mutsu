# A `while` that ends an `if` branch, in a specialized body: a call whose
# condition is false goes past the loop, not into it.

my $n = 0;
my $failed = 0;
sub check($got, $expected, $desc) {
    $n++;
    my $ok = $got eqv $expected;
    $failed++ unless $ok;
    say ($ok ?? 'ok' !! 'not ok') ~ " $n - $desc";
    say "# got $got.raku(), expected $expected.raku()" unless $ok;
}

class C {
    has $.k = 3;
    method id($x) { $x }
    method while-in-if($c) {
        my $i = 0;
        if $c { while $i < $!k { $i = $i + 1 } }
        self.id($i)
    }
    method while-in-else($c) {
        my $i = 0;
        if $c { $i = 7 } else { while $i < $!k { $i = $i + 1 } }
        self.id($i)
    }
    method for-in-if($c) {
        my $i = 0;
        if $c { for ^$!k { $i = $i + 1 } }
        self.id($i)
    }
    method next-in-while($c) {
        my $i = 0;
        my $odd = 0;
        if $c {
            while $i < 9 {
                $i = $i + 1;
                next if $i == 4;
                $odd = $odd + 1;
            }
        }
        self.id($odd * 10 + $i)
    }
}

say '1..4';
my $o = C.new;
for (while-in-if => (0, 3), while-in-else => (3, 7), for-in-if => (0, 3), next-in-while => (0, 89)) -> $case {
    my $method = $case.key;
    my @wrong = (^2000).grep({ $o."$method"($_ %% 2) != $case.value[$_ %% 2] });
    check @wrong.elems, 0, "a loop at the end of a branch: $method";
}

exit $failed ?? 1 !! 0;
