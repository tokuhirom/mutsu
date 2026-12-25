# A compiled method body calls methods that take a `*@args` slurpy
# (ADR-22989). The callers run often enough to be compiled before the call
# that is looked at. No `use Test`: it would keep some call forms out of the
# tier.

my $planned = 0;
sub is-eq($got, $want, $name) {
    $planned++;
    my $ok = $got.raku eq $want.raku;
    say ($ok ?? "ok" !! "not ok"), " $planned - $name";
    say "# got $got.raku(), expected $want.raku()" unless $ok;
}
sub warm(&f) { f() for ^400 }

class C {
    has $.k = 2;
    has @.kept;

    method sum(*@a) { my $t = 0; $t += $_ for @a; $t * $!k }
    method count(*@a, :$x = 1) { @a.elems * $x }
    method grows(*@a) { @a.push(9); @a.elems }
    method keeps(*@a) { @!kept = @a; @a[0] }
    method bumps(*@a) { $_++ for @a; @a.join('-') }
    method after($x, *@a, :$y = 3) { $x + @a.elems + $y }
    method writes(*@a) { (try { @a[0] = 7; 1 }) ?? "written" !! "read-only" }

    method call-sum($p, @q) { self.sum($p, 3) + self.sum(@q) + self.sum() }
    method call-count(@q is copy, $n) { my $x = $n; self.count(@q, 1, :$x) + self.count(5) }
    method call-grows(@q) { self.grows(@q) }
    method call-keeps($p) { self.keeps($p) }
    method call-bumps(@q, $n) { self.bumps(@q, $n) }
    method call-after(@q, $n) { my $y = $n; self.after($n, @q, :$y) ~ self.after($n) }
    method call-writes($n) { self.writes(1, 2) ~ " " ~ self.writes($n) }
    method call-tried($p) { my $r; try { $r = self.sum($p, 1) }; $! ?? "failed" !! $r }
}

my $c = C.new;
my @q = 1, 2, 4;
my $n = 5;
warm { $c.call-sum(1, @q) };
is-eq $c.call-sum(1, @q), 22, 'scalars, an array and no arguments';
warm { $c.call-count(@q, 2) };
is-eq $c.call-count(@q, 2), 9, 'a slurpy with a named argument';
warm { $c.call-grows(@q) };
is-eq $c.call-grows(@q), 4, 'the callee pushes to its slurpy';
is-eq @q, [1, 2, 4], '... which is not the caller\'s array';
warm { $c.call-keeps(8) };
is-eq $c.call-keeps(8), 8, 'the callee stores its slurpy in an attribute';
is-eq $c.kept, [8], '... and the attribute has the elements';
warm { $c.call-bumps(@q, $n) };
is-eq $c.call-bumps(@q, $n), "2-3-5-6", 'the callee writes the elements';
is-eq (@q, $n).raku, ([1, 2, 4], 5).raku, '... and the caller\'s values stay';
warm { $c.call-after(@q, 2) };
is-eq $c.call-after(@q, 2), "75", 'a positional before the slurpy';
warm { $c.call-writes($n) };
is-eq $c.call-writes($n), "read-only written", 'bare values make read-only elements';
warm { $c.call-tried(3) };
is-eq $c.call-tried(3), 8, 'a call in a try';
is-eq $c.call-tried("x"), "failed", '... whose callee dies';
is-eq $c.call-tried(4), 10, '... and the next call';
say "1..$planned";
