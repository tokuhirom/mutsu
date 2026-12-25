# `last` in a loop over a list that went back into its kernel. Run by
# t/control/loop-kernel-list-last.t. Each loop leaves its kernel at item 5.
my @a = ^20_000; my $list = (^20_000).List;
my @w = (^20_000).map({ "w$_" });
for 6, 50, 69, 70, 71, 100, 300, 1000, 9999, 19_999 -> $l {
    my $c = 0; my $s = ''; my @out;
    for @a { $c++; if $_ == 5 { $s ~= 'z' }; last if $_ == $l }
    @out.push: $c;
    $c = 0;
    for @a -> $x { $c++; if $x == 5 { $s ~= 'z' }; last if $x == $l }
    @out.push: $c;
    $c = 0;
    for $list.list -> $x { $c++; if $x == 5 { $s ~= 'z' }; last if $x == $l }
    @out.push: $c;
    $c = 0; my %h;
    for @w -> $w { %h{$w}++; $c++; if $c == 5 { %h<x> = [1] }; last if $c > $l }
    @out.push: $c, %h.elems;
    # Array items the loop itself adds after it is over are not visited.
    my @b = ^2000; $c = 0;
    for @b -> $x { $c++; if $x == 5 { $s ~= 'z' }; if $x == $l { @b.push(1); last } }
    @out.push: $c, @b.elems;
    # The outer loop goes on.
    $c = 0;
    for 1, 2, 3 { for @a -> $x { $c++; if $x == 5 { $s ~= 'z' }; last if $x == $l } }
    @out.push: $c, $s.chars;
    say "last at $l: @out[]";
}

# The other ways out of an iteration or of the loop, taken after the bail.
sub leave(@items, $l) { my $s = ''; for @items -> $x { if $x == 5 { $s ~= 'z' }; return $x if $x == $l }; -1 }
sub leave-topic(@items, $l) { my $s = ''; for @items { if $_ == 5 { $s ~= 'z' }; return $_ if $_ == $l }; -1 }
for 6, 70, 100, 1000, 19_999 -> $l {
    my $s = ''; my $c = 0; my $n = 0; my @out;
    for @a -> $x { if $x == 5 { $s ~= 'z' }; next if $x > $l; $c++ }
    @out.push: $c;
    $c = 0;
    for @a { if $_ == 5 { $s ~= 'z' }; next if $_ % 3 == 0; last if $_ > $l; $c++ }
    @out.push: $c;
    $c = 0;
    for @a -> $x { $c++; if $x == 5 { $s ~= 'z' }; if $x == $l && $n < 2 { $n++; redo } }
    @out.push: $c;
    $c = 0;
    GRID: for 1, 2, 3 { for @a -> $x { $c++; if $x == 5 { $s ~= 'z' }; last GRID if $x == $l } }
    @out.push: $c;
    $c = 0;
    ROW: for 1, 2, 3 { for @a -> $x { $c++; if $x == 5 { $s ~= 'z' }; next ROW if $x == $l }; $c = -1 }
    @out.push: $c;
    $c = 0;
    INNER: for @a -> $x { $c++; if $x == 5 { $s ~= 'z' }; last INNER if $x == $l }
    @out.push: $c;
    $c = 0;
    for @a -> $x { if $x == 5 { $s ~= 'z' }; for ^3 { last if $_ == 1; $c++ }; last if $x == $l }
    @out.push: $c;
    @out.push: leave(@a, $l), leave-topic(@a, $l), $s.chars;
    say "out at $l: @out[]";
}
