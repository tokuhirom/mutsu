# ADR-9291 D11 binds in loops: `$t := $w` of a variable the routine does
# not own, and `my $x := $u` in the body. t/vm/binding/bind-local-outer-decl.t runs
# this file with the fused bind on and off and with loop kernels off, and
# compares the answers with rakudo's.
my $tag = 'outer';
my $w = 1;
my Int $typed = 5;
my $ro := 7;

# The target aliases the outer variable both ways after the loop.
sub rebind(int $n) {
    my int $i = 0;
    my $t;
    while $i < $n { $t := $w; $i = $i + 1 }
    $t = $t + 10;
    "$tag $w {$t}"
}
say rebind(300);
$w = 1;

# Assigning through the alias in the loop writes the outer variable.
sub write-through(int $n) {
    my int $i = 0;
    my $t;
    while $i < $n { $t := $w; $t = $t + 1; $i = $i + 1 }
    "$tag $w"
}
say write-through(300);
$w = 1;

# A typed outer variable keeps its constraint through the alias.
sub typed(int $n) {
    my int $i = 0;
    my $t;
    while $i < $n { $t := $typed; $i = $i + 1 }
    "$tag $t {(try { $t = 'a'; 'assigned' }) // 'died'}"
}
say typed(300);

# A readonly outer binding stays readonly through the alias.
sub readonly(int $n) {
    my int $i = 0;
    my $t;
    while $i < $n { $t := $ro; $i = $i + 1 }
    "$tag $t {(try { $t = 1; 'assigned' }) // 'died'}"
}
say readonly(300);

# A closure made before the loop sees the target's new binding.
sub closure-before(int $n) {
    my int $i = 0;
    my $t = 'start';
    my &peek = { $t };
    while $i < $n { $t := $w; $i = $i + 1 }
    $w = 42;
    my $r = "$tag {peek()}";
    $w = 1;
    $r
}
say closure-before(300);

# A loop that runs no iteration leaves the target alone.
sub no-iteration(int $n) {
    my int $i = 0;
    my $t = 'kept';
    while $i < $n { $t := $w; $i = $i + 1 }
    "$tag $t"
}
say no-iteration(0);

# `my $x := $u` in the body: a fresh alias each iteration.
sub decl-unused(int $n) {
    my int $i = 0;
    my $u = 3;
    while $i < $n { my $x := $u; $i = $i + 1 }
    "$tag $i $u"
}
say decl-unused(300);

sub decl-write(int $n) {
    my int $i = 0;
    my $u = 0;
    while $i < $n { my $x := $u; $x = $x + 1; $i = $i + 1 }
    "$tag $u"
}
say decl-write(300);

# Closures made in the loop each hold the alias of their iteration.
sub decl-closures(int $n) {
    my int $i = 0;
    my @c;
    my $s = 10;
    while $i < $n { my $x := $s; @c.push({ $x }); $i = $i + 1 }
    $s = 11;
    "$tag {@c.map({ $_() }).join(',')}"
}
say decl-closures(3);

# A native source.
sub decl-native(int $n) {
    my int $i = 0;
    my int $k = 4;
    while $i < $n { my $x := $k; $i = $i + 1 }
    "$tag $i $k"
}
say decl-native(300);
