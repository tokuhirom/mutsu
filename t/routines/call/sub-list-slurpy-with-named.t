use Test;

# A sub with a plain `*@r` and a named parameter is bound on the light call
# path (#22600). Every group runs twice, so the second pass takes the cached
# call site.

plan 2;

sub both(*@r, :$x) { (@r.raku, $x.raku).join('|') }
sub lead($a, *@r, :$x = 5, *%o) { "$a|{@r.raku}|$x|{%o.sort.map({ .key ~ .value })}" }
sub store(*@r, :$x) { @r.push(9); @r[0] = 7; "{@r}" }
sub bump(*@r, :$x) { @r[0]++; @r[0] }
sub closure(*@r, :$n) { my &c = { @r.elems + ($n // 0) }; c() }
sub renamed(*@r, :to(:$t)) { "{@r.elems}-{$t // 'none'}" }
sub again(*@r, :$d = 0) { $d >= 3 ?? @r.join(',') !! again(|@r, $d, d => $d + 1) }
sub pair-of(*@a, *@b, :$x) { "{@a.elems} {@b.elems}" }
sub dies(&c) { my $r = try c(); $!.defined ?? 'died' !! "lived: $r" }

for 'first', 'second' -> $pass {
    subtest "$pass pass" => {
        plan 35;
        my @a = 1, 2;
        my $s = 3;
        my %h = p => 1;
        my $it = [4, 5];

        is both(), '[]|Any', 'no argument';
        is both(1, 2), '[1, 2]|Any', 'positionals only';
        is both(1, 2, x => 3), '[1, 2]|3', 'the named one last';
        is both(x => 3, 1, 2), '[1, 2]|3', 'the named one first';
        is both(1, x => 3, 2), '[1, 2]|3', 'the named one between';
        is both(@a, $s, $it, x => $s), '[1, 2, 3, [4, 5]]|3', 'variables: an array flattens, an itemized one does not';
        is both($(1, 2), x => 1), '[(1, 2),]|1', 'an itemized list';
        is both((1, (2, 3)), x => 1), '[1, 2, 3]|1', 'a nested list';
        is both(1..3, x => 1), '[1, 2, 3]|1', 'a range';
        is both(%h, x => 1), '[:p(1)]|1', 'a hash';
        is both((p => 1), x => 1), '[:p(1)]|1', 'a parenthesized pair is positional';
        is both(|@a, |%(x => 4)), '[1, 2]|4', 'a slipped array and hash';
        is both((1, 2).map(* + 1), x => 1), '[2, 3]|1', 'a Seq';
        is both(Any, Int, x => 1), '[Any, Int]|1', 'type objects';
        is both((), x => 1), '[]|1', 'an empty list';
        is both(slip(1, 2), x => 1), '[1, 2]|1', 'a Slip';
        is both([1, [2, 3]], x => 1), '[1, [2, 3]]|1', 'an array of arrays';

        is lead(1), '1|[]|5|', 'a default, nothing left over';
        is lead(1, 2, 3, x => 4, y => 5), '1|[2, 3]|4|y5', 'with a leading parameter and a *%o';
        is lead(1, y => $s), '1|[]|5|y3', 'a variable into the *%o';
        is lead(@a, @a, z => 1), '1 2|[1, 2]|5|z1', 'an array for the leading parameter';

        is store($s, @a, x => 1), '7 1 2 9', 'the slurpy is an Array of its own';
        is $s, 3, 'a store into it does not reach a scalar argument';
        is "{@a}", '1 2', 'nor an array argument';
        is bump($s, x => 1), 4, 'an element is writable when an argument is a variable';
        is $s, 3, 'and is not that variable';
        is dies({ bump(5, x => 1) }), 'died', 'a literal argument gives a read-only element';

        is closure(1, 2, n => 3), 5, 'a closure in the body';
        is closure(1, 2), 2, 'and without the named argument';
        is renamed(1, to => 2), '1-2', 'a renamed parameter by its outer name';
        is renamed(1, 2, t => 3), '2-3', 'and by its inner name';
        is again('q'), 'q,0,1,2', 'recursion';
        is pair-of(1, 2, x => 1), '2 0', 'a second slurpy stays empty';
        is dies({ both(1, y => 2) }), 'died', 'an unexpected named argument';
        is both(1, x => 'late', x => 'last'), '[1]|"last"', 'the last of two equal names wins';
    }
}
