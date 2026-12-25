# Loops over a list that leave their loop kernel and go back in (#23969).
# Run by t/control/loop-kernel-list-reentry.t with kernels on and off.
my @out;

# A plain array, a named parameter.
my @a = ^5000;
my $s = 0; my @seen;
for @a -> $x { $s += $x; if $x % 1000 == 5 { @seen.push("at $x") } }
@out.push: "named $s @seen[]";

# The topic, over a list that is not an array.
$s = 0; @seen = ();
for (1..3000).map(* * 2).List { $s += $_; if $_ % 500 == 0 { @seen.push(~$_) } }
@out.push: "topic $s @seen[]";
$s = 0; my $q = 0;
for @a { $s += $_; if $_ % 700 == 699 { $q = $q + "1" } }
@out.push: "slot topic $s $q";

# Bails every few iterations.
for 1, 2, 3, 16, 17, 18, 63, 64, 65 -> $k {
    my $t = 0; my $n = 0;
    for @a -> $x { $t += $x; if $x % $k == 0 { $n = $n + "1".Int } }
    @out.push: "every $k $t $n";
}

# The branch changes items the loop has not reached.
my @b = ^4000;
$s = 0;
for @b -> $x { $s += $x; if $x == 700 { @b[701] = 100_000; @b[3500] = 7 } }
@out.push: "store $s";
@b = ^4000; $s = 0;
for @b -> $x { $s += $x; if $x == 700 { @b.splice(701, 1, 100_000); @b.splice(3500, 1, 7) } }
@out.push: "splice $s";

# The branch makes the array longer, then shorter.
@b = ^2000; $s = 0; my $c = 0;
for @b -> $x { $s += $x; $c++; if $x == 900 { @b.append(5000 .. 5400) } }
@out.push: "grow $s $c";
@b = ^2000; $s = 0; $c = 0;
for @b -> $x { $s += $x; $c++; if $x == 900 { @b.splice(1500) } }
@out.push: "shrink $s $c";

# The branch replaces the whole array: the loop keeps the old items.
@b = ^2000; $s = 0; $c = 0;
for @b -> $x { $s += $x; $c++; if $x == 900 { @b = 1, 2, 3 } }
@out.push: "assign $s $c @b[]";

# An item of another type further on.
@b = ^2000; $s = 0; $c = 0;
for @b -> $x { $s += $x; $c++; if $x == 900 { @b.splice(1700, 1, 2.5) } }
@out.push: "type $s $c";

# `last` and `next` after going back in.
$s = 0;
for @a -> $x { if $x % 700 == 3 { @seen.push($x) }; next if $x %% 2; last if $x > 4000; $s += $x }
@out.push: "last $s";

# Strings as hash keys.
my %h; my @w = (^3000).map({ "k" ~ $_ % 7 }); my $m = 0; my $i = 0;
for @w -> $w { %h{$w}++; $i++; if $i % 400 == 0 { $m += $w.chars } }
@out.push: "words $m " ~ %h.sort.map({ .key ~ .value }).join(" ");

# An exception out of the branch, and the variable of that name afterwards.
my $x = "outer"; $s = 0;
try { for @a -> $x { $s += $x; if $x % 1000 == 999 { @seen.push(1); die "stop" if $x > 3000 } } }
@out.push: "die $s $x $!";

# The value of the loop variable captured in the branch.
my @subs; $s = 0;
for @a -> $x { $s += $x; if $x % 1500 == 1 { @subs.push({ $x }) } }
@out.push: "closures $s " ~ @subs.map({ .() }).join(",");

# Inside gather.
my @g = gather for @a -> $x { $s += $x; if $x % 1234 == 0 { take $x } };
@out.push: "gather $s @g[]";

.say for @out;
