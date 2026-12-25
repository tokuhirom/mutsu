# Loops over an array whose body pushes, stores into an array or calls a sub
# (#24032). Run by t/control/loop-kernel-list-array-writes.t, kernels on and off.
my @out;
my @a = ^3000;
my $s = 0; my $c = 0;

# A push to another array, always and rarely.
my @r;
for @a -> $x { @r.push($x) }
@out.push: "push {@r.elems} {@r[2999]}";
@r = ();
for @a -> $x { $s += $x; if $x % 1000 == 5 { @r.push("at $x") } }
@out.push: "rare push $s @r[]";

# A store into another array.
my @d = 0 xx 3000;
for @a -> $x { @d[$x] = $x * 2 }
@out.push: "store {@d[1]} {@d[2999]} {@d.sum}";

# A push to and a store into the array the loop runs over.
my @b = ^50; $s = 0; $c = 0;
for @b -> $x { $s += $x; $c++; @b.push($x + 1) if $x < 60 }
@out.push: "own push $s $c {@b.elems}";
@b = 0 xx 200; $s = 0;
for @b -> $x { $s += $x; $c++; @b[($c + 1) % 200] = $x + 1 }
@out.push: "own store $s {@b[199]}";

# The same array under another name.
@b = ^50; $s = 0; $c = 0;
my @alias := @b;
for @b -> $x { $s += $x; $c++; @alias.push(7) if $c < 100 }
@out.push: "alias push $s $c";
@b = 1 xx 300; $s = 0; $c = 0;
for @b -> $x { $c++; $s += $x; @alias[299 - $x] = 50 }
@out.push: "alias store $s";

# The name is bound to the array in a rare branch, and pushed to afterwards.
@b = ^1000; $s = 0; $c = 0;
my @t;
for @b -> $x { $s += $x; $c++; if $x == 500 { @t := @b }; @t.push(1) if $c < 900 }
@out.push: "late alias $s $c {@b.elems}";

# Strings, read in place.
my @w = (^2000).map({ "w" ~ $_ % 5 }); my %h; my @n; $c = 0;
for @w -> $w { %h{$w}++; @n.push($c); $c++ }
@out.push: "words {%h.sort.map({ .key ~ .value }).join(' ')} {@n.elems}";
%h = (); $c = 0;
for @w -> $w { %h{$w}++; $c++; if $c == 1000 { @w.push("last") } }
@out.push: "own words {%h.sort.map({ .key ~ .value }).join(' ')}";

# Sub calls: one the kernel can make, one that changes the array itself.
sub twice($n) { $n * 2 }
$s = 0;
for @a -> $x { $s += twice($x) }
@out.push: "sub $s";
sub grow($n) { @b.push($n) if @b.elems < 1200; $n }
@b = ^1000; $s = 0; $c = 0;
for @b -> $x { $s += grow($x); $c++ }
@out.push: "growing sub $s $c";
$s = 0;
for @a -> $x { $s += $x; grow($x) if $x % 700 == 3 }
@out.push: "rare sub $s";

# `last` after a push.
@r = ();
for @a -> $x { last if $x == 1234; @r.push($x) }
@out.push: "last {@r.elems}";

.say for @out;
