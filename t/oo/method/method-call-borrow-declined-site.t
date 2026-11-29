use Test;

# ADR-19599 D1: a borrowable method-call site remembers, per receiver class
# and method generation, that its site-cache answer does not borrow, and skips
# the cache probe on later calls. That memo is a hint: a site that declines for
# one receiver class must still borrow, or call, correctly for another, and a
# change to the methods (a new method, a mixin) must be seen at once. Every site runs in a loop so the site cache, the kernels and the JIT
# are all warm.

plan 6;

class Plain {
    has $.n;
    # Not an accessor and too involved for a method kernel: the site's answer
    # is a plan replay or the full call, which never borrows.
    method v() { my @parts = ($!n, $!n); [+] @parts }
}

class Acc {
    has $.n;
    method v() { $!n }
}

class Gen {
    has $.v;
}

{
    my $total = 0;
    for ^3 -> $round {
        for ^60 {
            my $o = $round == 1 ?? Acc.new(n => $_) !! Plain.new(n => $_);
            $total += $o.v;
        }
    }
    is $total, 2 * (^60).sum + (^60).sum + 2 * (^60).sum,
        'one site, a declining class then a borrowing one then the first again';
}

{
    my $g = Gen.new(v => 5);
    my $s = 0;
    $s += $g.v for ^100;
    is $s, 500, 'a generated accessor read on a borrowed receiver';
    Gen.^add_method('twice', method () { $.v * 2 });
    my $t = 0;
    $t += $g.v for ^100;
    is $t, 500, 'the same site after a method was added to the class';
    is $g.twice, 10, 'the added method answers';
}

role Doubled {
    method v() { 2 * callsame }
}

{
    my $p = Plain.new(n => 3);
    my @seen;
    for ^150 {
        $p = $p but Doubled if $_ == 100;
        @seen.push: $p.v;
    }
    is @seen[0], 6, 'the call before the mixin';
    is @seen[149], 12, 'the same site sees the mixed-in method';
}
