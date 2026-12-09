use Test;

# A loop body's `state` variables are written back to the state store after
# each iteration, and the writeback is skipped when the store already holds
# the variable's own cell (#7573). Every way of changing the variable must
# still persist.

plan 7;

{
    my @seen;
    for ^4 { @seen.push(++$) }
    is @seen.join(','), '1,2,3,4', 'an anonymous state counter in a loop body';
}

{
    my @seen;
    for ^3 { state $n = 10; $n += 5; @seen.push($n) }
    is @seen.join(','), '15,20,25', 'a named state scalar updated by assignment';
}

{
    my @seen;
    for ^3 { state @a; @a.push($_); @seen.push(@a.elems) }
    is @seen.join(','), '1,2,3', 'a state array grows in place';
}

{
    my @seen;
    for ^3 { state %h; %h{$_} = 1; @seen.push(%h.elems) }
    is @seen.join(','), '1,2,3', 'a state hash grows in place';
}

{
    my @seen;
    for ^3 { state $s = 'a'; $s ~~ s/a/b/; @seen.push($s); $s = 'a' if $s eq 'b' }
    is @seen.join(','), 'b,b,b', 'a substitution on a state scalar persists';
}

{
    my @seen;
    for ^3 { state $x = 0; my $r := $x; $r++; @seen.push($x) }
    is @seen.join(','), '1,2,3', 'a write through a binding persists';
}

{
    sub run() { my @seen; for ^2 { @seen.push(++$) }; @seen.join(',') }
    is (run(), run()).join('|'), '1,2|1,2', 'a loop statement restarts its body state per execution';
}
