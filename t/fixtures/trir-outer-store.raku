use nqp;

# Fixture for t/vm/codegen/adr20992-trir-outer-store.t: a TRIR routine
# assigns a free scalar of an enclosing scope through its shared cell
# (ADR-20992 B.3's write half, JSON::Fast's `$comma = ...`). Every routine
# is called at least twice.

# Nested subs that grow and shrink the enclosing activation's `str` scalar,
# the shape of JSON::Fast's `pretty-*` helpers, and a reader that sees each
# write. Each `render` activation has its own `$comma`.
sub render(int $depth, int $spacing) {
    my str @out;
    my str $spaces = ' ' x $spacing;
    my str $comma = ",";
    sub indent(--> Nil) { $comma = nqp::concat($comma, $spaces) }
    sub dedent(int $by --> Nil) { $comma = nqp::substr($comma, 0, nqp::sub_i(nqp::chars($comma), $by)) }
    sub mark(str $s --> Nil) { nqp::push_s(@out, $s); nqp::push_s(@out, $comma) }
    my int $i = 0;
    while $i < $depth { indent(); mark('i'); $i = $i + 1 }
    while $i > 0 { dedent($spacing); mark('d'); $i = $i - 1 }
    nqp::join('|', @out)
}

# The cell's own constraint is checked on the write, as the untyped
# store checks it: a nominal type and a `where` subset.
sub typed($v) {
    my Int $n = 1;
    sub put-n($x --> Nil) { $n = $x }
    put-n($v);
    put-n($v);
    $n
}
sub refined($v) {
    my $n where * > 0 = 1;
    sub put-w($x --> Nil) { $n = $x }
    put-w($v);
    $n
}

# A program-scope variable written from a routine, read back after.
my $top = 'a';
sub top-set(Str $v) { $top = $v; 1 }

# A variable bound to another one's container writes that container, and
# one bound to a Proxy runs its STORE.
my $base = 1;
my $alias := $base;
sub alias-set($v) { $alias = $v; 1 }
my $stored = 0;
my $proxied := Proxy.new(FETCH => -> $ { $stored }, STORE => -> $, $n { $stored = $n * 2 });
sub proxy-set($v) { $proxied = $v; 1 }

for ^2 {
    say 'render => ', render(2, 2), ' ', render(1, 3);
    say 'typed => ', typed(3), ' ', (try typed('x')) // $!.message;
    say 'refined => ', refined(4), ' ', (try refined(-1)) // $!.message;
    top-set('b');
    top-set('c');
    say 'top => ', $top;
    alias-set(7);
    proxy-set(5);
    say 'bound => ', $base, ' ', $alias, ' ', $stored, ' ', $proxied;
}
