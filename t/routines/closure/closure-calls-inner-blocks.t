use Test;

# Closures held in variables whose body makes bare blocks and placeholder
# blocks.

plan 17;

{
    my &pairs = -> $x { (1, 2, 3, 4).map({ $^a * $^b + $x }).join(',') };
    is (pairs(1), pairs(2)).join('|'), '3,13|4,14', 'placeholders';
    my &least = -> $x { (3, 1, 2).sort({ ($^a <=> $^b) * $x }).join(',') };
    is (least(1), least(-1)).join('|'), '1,2,3|3,2,1', 'a comparator with placeholders';
    my &mine = -> $x { my $t = 0; (1, 2).map({ my $x = $_; $t += $x }).eager; "$x$t" };
    is (mine(7), mine(8)).join(','), '73,83', 'a block with its own $x';
    my &kept = -> $x { my @s; for 1, 2 -> $i { @s.push({ $i * $x }) }; @s.map({ $_() }).join(',') };
    is (kept(1), kept(3)).join('|'), '1,2|3,6', 'blocks made in a loop of the body';
    my &again = -> $x { (1, 2).map({ (1, 2).map({ $_ * $x }).sum + $_ }).join(',') };
    is (again(1), again(2)).join('|'), '4,5|7,8', 'a topic inside a topic';
}

{
    my &matched = -> $x { ('a1', 'b2').map({ $_ ~~ /\d/; "$x$/" }).join(',') };
    is (matched('p'), matched('q')).join('|'), 'p1,p2|q1,q2', '$/ of an inner block';
    'zz' ~~ /z/;
    matched('p') for ^2;
    is ~$/, '2', '... is the one around the blocks';
    my $count = 0;
    my &bump = -> $x { (1, 2).map({ $count++ }).eager; $x };
    bump(1) for ^3;
    is $count, 6, 'a block that counts outside';
    my &nexts = -> $x { (1, 2, 3).map({ next if $_ == $x; $_ }).join(',') };
    is (nexts(1), nexts(3)).join('|'), '2,3|1,2', 'next in an inner block';
    my &lasts = -> $x { (1, 2, 3).map({ last if $_ == $x; $_ }).join(',') };
    is (lasts(2), lasts(3)).join('|'), '1|1,2', 'last in an inner block';
    my &dies = -> $x { (1, 2).map({ die "at $_" if $_ == $x; $_ }).join(',') };
    is ((try dies(1)) // $!.message, dies(3)).join('|'), 'at 1|1,2', 'die in an inner block';
    my &whens = -> $x { (1, 2, 'a').map({ when $x { 'x' }; when Str { 's' }; default { 'd' } }).join };
    is (whens(1), whens(2)).join('|'), 'xds|dxs', 'when in an inner block';
}

# A closure made by a call is no part of the loop the call runs in.
{
    my @c;
    for (10, 20) -> $v {
        my $x = $v;
        my $get = -> { -> { $x } }();
        my $bump = -> { -> { $x += 1 } }();
        my &sums = -> $n { (1, 2).map({ $x += $_ * $n }).join(',') };
        @c.push: ($get, $bump, &sums);
    }
    my @seen;
    for @c -> ($get, $bump, $sums) {
        $bump();
        @seen.push: ($get(), $sums(1), $sums(2), $get()).join(' ');
    }
    is @seen.join('|'), '20 12,14 16,20 20|30 22,24 26,30 30', 'closures made in a loop share its variable';
    my @made;
    for 1 .. 3 -> $i { my $y = $i * 10; @made.push(-> $n { -> { $y + $n + $i } }) }
    is @made.map({ $_(1)() }).join(','), '12,23,34', '... and each round has its own';
    my @nested;
    for 1 .. 2 -> $z {
        for 1 .. 2 -> $x {
            my &f = -> $n { (1, 2).map({ $_ * $x + $z * $n }).join('/') };
            @nested.push: f(1) ~ ' ' ~ f(2);
        }
    }
    is @nested.join(', '), '2/3 3/4, 3/5 4/6, 3/4 5/6, 4/6 6/8', 'called in a loop in a loop';
}

{
    sub maker($q) { my $z = $q; [-> $n { -> { $z + $n } }, -> $n { (1,).map({ $z += $n }).eager; $z }] }
    my ($p, $q) = maker(1), maker(100);
    sub use-it($f, $z) { my $k = -> $n { $f[1]($n) + $z }; $k(5) }
    is (use-it($p, 1000), use-it($q, 2000), use-it($p, 3000)).join(','), '1006,2105,3011',
        'a closure called from another with a variable of the same name';
    is ($p[0](1)(), $q[0](1)()).join(','), '12,106', '... whose sibling reads the same variable';
}
