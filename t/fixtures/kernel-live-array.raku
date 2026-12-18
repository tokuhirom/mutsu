# Loops that read and store one array (`ElemSlot::live`): each may run as a
# loop kernel whose reads see the array as it is now, and must answer as the
# generic path does.
my @a = (^20_000).map({ $_ * 3 % 1000 });
for 0 ..^ @a.elems -> $i { @a[$i] = @a[$i] + 1; }
say @a[0], ' ', @a[999], ' ', [+] @a;

# Each element from the previous one's store.
my @p = 1, |(0 xx 9_999);
for 1 ..^ @p.elems -> $i { @p[$i] = @p[$i - 1] + $i; }
say @p[*-1];

# Growing the array as it is read.
my @g = 1;
for 0 ..^ 5_000 -> $i { @g[$i + 1] = @g[$i] + 2; }
say @g.elems, ' ', @g[*-1];

# An overflow part way: the iteration bails before its store.
my @o = 9223372036854775000 xx 3_000;
for 0 ..^ @o.elems -> $i { @o[$i] = @o[$i] + $i; }
say @o[2_999];

# Num elements.
my @n = (^3_000).map(* / 2e0);
for 0 ..^ @n.elems -> $i { @n[$i] = @n[$i] * 2e0; }
say @n[2_999];

# Work after the store keeps the generic path.
my @w = ^3_000;
my $t = 0;
for 0 ..^ @w.elems -> $i { @w[$i] = @w[$i] * 2; $t += @w[$i]; }
say $t;
