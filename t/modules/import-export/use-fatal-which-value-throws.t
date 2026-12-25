use Test;

# `use fatal`, and `try`, throw the Failure a condition or a value reads, where rakudo does.
# Each row is a program and everything it prints, the errors included.

my @rows =
    ｢sub f { fail "a" }; sub t { use fatal; my $y = (f()) || 5; say $y; Nil }; t()｣
        => ｢a
  in sub t at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; sub t { use fatal; my $y = (f()) ?? 3 !! 5; say $y; Nil }; t()｣
        => ｢a
  in sub t at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; sub t { use fatal; my $y = !(f()); say $y; Nil }; t()｣
        => ｢a
  in sub t at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; sub t { use fatal; my $y = ?(f()); say $y; Nil }; t()｣
        => ｢a
  in sub t at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; sub t { use fatal; while (f()) { }; say 5; Nil }; t()｣
        => ｢a
  in sub t at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; sub t { use fatal; say 6 unless (f()); say 5; Nil }; t()｣
        => ｢a
  in sub t at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; sub t { use fatal; say 5 without f(); Nil }; t()｣
        => ｢a
  in sub t at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; sub t { use fatal; say 5 with f(); say 6; Nil }; t()｣
        => ｢a
  in sub t at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; sub t { use fatal; if 0 { } elsif f() { } else { say 6 }; Nil }; t()｣
        => ｢6
｣,
    ｢sub f { fail "a" }; sub t { use fatal; with Any { } orwith f() { } else { say 6 }; Nil }; t()｣
        => ｢a
  in sub t at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; sub t { use fatal; without f() { say 6 }; Nil }; t()｣
        => ｢a
  in sub t at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; sub t { use fatal; my $r = do with f() { 1 } else { 4 }; say $r; Nil }; t()｣
        => ｢a
  in sub t at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; sub t { use fatal; my $r = do unless f() { 4 }; say $r; Nil }; t()｣
        => ｢4
｣,
    ｢sub f { fail "a" }; sub t { use fatal; my $r = (4 unless f()); say $r; Nil }; t()｣
        => ｢4
｣,
    ｢sub f { fail "a" }; sub t { use fatal; my $r = (4 if f()); say $r.raku; Nil }; t()｣
        => ｢Empty
｣,
    ｢sub f { fail "a" }; sub t { use fatal; if f() -> $x { say 1 } else { say 2 }; Nil }; t()｣
        => ｢2
｣,
    ｢sub f { fail "a" }; sub t { use fatal; my $x = (f() orelse 5); say $x; Nil }; t()｣
        => ｢a
  in sub t at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; sub t { use fatal; my $x = (f() andthen 5); say $x.raku; Nil }; t()｣
        => ｢a
  in sub t at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; sub t { use fatal; my $x = f() // 5; say $x; Nil }; t()｣
        => ｢5
｣,
    ｢sub f { fail "a" }; sub t { use fatal; repeat { print 1 } while f(); say 3; Nil }; t()｣
        => ｢13
｣,
    ｢sub f { fail "a" }; sub t { use fatal; loop (; f() ;) { }; say 3; Nil }; t()｣
        => ｢3
｣,
    ｢sub f { fail "a" }; sub t { use fatal; if not f() { say 3 }; Nil }; t()｣
        => ｢3
｣,
    ｢use fatal; sub f { fail "a" }; my $x = f() // 4; say $x｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢use fatal; sub f { fail "a" }; sub t { my $x = f() // 4; say $x }; t()｣
        => ｢a
  in sub f at -e line 1
  in sub t at -e line 1
  in block <unit> at -e line 1

｣,
    ｢use fatal; sub f { fail "a" }; sub t { use fatal; my $x = f() // 4; say $x }; t()｣
        => ｢a
  in sub f at -e line 1
  in sub t at -e line 1
  in block <unit> at -e line 1

｣,
    ｢use fatal; sub f { fail "a" }; my $x = f() || 4; say $x｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢use fatal; sub f { fail "a" }; if f() { say 1 } else { say 2 }｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢use fatal; sub f { fail "a" }; say so f()｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢use fatal; sub f { fail "a" }; say defined f()｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢use fatal; sub f { fail "a" }; say f().defined｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢use fatal; my $x = "a".Int // 4; say $x｣
        => ｢4
｣,
    ｢use fatal; my $x = +"a" // 4; say $x｣
        => ｢4
｣,
    ｢sub f { fail "a" }; try { my $x = do unless f() { 4 }; say $x; Nil }; say $!.defined｣
        => ｢4
False
｣,
    ｢sub f { fail "a" }; try { my $x = (4 unless f()); say $x; Nil }; say $!.defined｣
        => ｢4
False
｣,
    ｢sub f { fail "a" }; try { my $x = (4 with f()); say $x.raku; Nil }; say $!.defined｣
        => ｢True
｣,
    ｢sub f { fail "a" }; try { my $x = (4 without f()); say $x.raku; Nil }; say $!.defined｣
        => ｢True
｣,
    ｢sub f { fail "a" }; try { my @x = (4 while f()); say @x.raku; Nil }; say $!.defined｣
        => ｢True
｣,
    ｢sub f { fail "a" }; try { my @x = do until !f() { 4 }; say @x.raku; Nil }; say $!.defined｣
        => ｢[]
False
｣,
    ｢sub f { fail "a" }; try { my @x = do repeat { 4 } while f(); say @x.raku; Nil }; say $!.defined｣
        => ｢True
｣,
    ｢sub f { fail "a" }; try { my @x = (loop (; f() ;) { 4 }); say @x.raku; Nil }; say $!.defined｣
        => ｢True
｣,
    ｢sub f { fail "a" }; try { while f() -> $x { say 1 }; say 5; Nil }; say $!.defined｣
        => ｢5
False
｣,
    ｢sub f { fail "a" }; try { until !f() { say 1 }; say 5; Nil }; say $!.defined｣
        => ｢5
False
｣,
    ｢sub f { fail "a" }; try { say 9 while f(); say 5; Nil }; say $!.defined｣
        => ｢5
False
｣,
    ｢sub f { fail "a" }; try { unless f() -> $x { say 1 }; Nil }; say $!.defined｣
        => ｢1
False
｣,
    ｢sub f { fail "a" }; try { if 0 { } elsif f() -> $x { } else { say 6 }; Nil }; say $!.defined｣
        => ｢6
False
｣,
    ｢sub f { fail "a" }; try { my $r = do if 0 { 3 } elsif f() { 4 } else { 6 }; say $r; Nil }; say $!.defined｣
        => ｢6
False
｣,
    ｢sub f { fail "a" }; try { if 0 { 3 } elsif f() { 4 } else { say 6; 6 } }; say $!.defined｣
        => ｢6
False
｣,
    ｢sub f { fail "a" }; try { repeat { print 1 } until !f(); say 3; Nil }; say $!.defined｣
        => ｢13
False
｣,
    ｢sub f { fail "a" }; try { my $x = 3; $x = 4 if f(); say $x; Nil }; say $!.defined｣
        => ｢3
False
｣,
    ｢sub f { fail "a" }; try { my @a = grep { f() ?? 1 !! 0 }, 1, 2; say @a.raku; Nil }; say $!.defined｣
        => ｢[]
False
｣,
    ｢sub f { fail "a" }; try { my $x = (f() ^^ 4); say $x; Nil }; say $!.defined｣
        => ｢True
｣,
    ｢sub f { fail "a" }; try { say (not f()); Nil }; say $!.defined｣
        => ｢True
False
｣,
    ｢sub f { fail "a" }; try { say defined(f()); Nil }; say $!.defined｣
        => ｢False
False
｣,
    ｢sub f { fail "a" }; try { say f().defined; Nil }; say $!.defined｣
        => ｢True
｣,
    ｢sub f { fail "a" }; try { say f().Bool; Nil }; say $!.defined｣
        => ｢True
｣,
    ｢sub f { fail "a" }; try { say f().so; Nil }; say $!.defined｣
        => ｢True
｣,
    ｢sub f { fail "a" }; try { my @a = map { f() ?? 1 !! 0 }, 1, 2; say @a.raku; Nil }; say $!.defined｣
        => ｢[0, 0]
False
｣,
    ｢sub f { fail "a" }; try { my @a = map { f() // 1 }, 1, 2; say @a.raku; Nil }; say $!.defined｣
        => ｢[1, 1]
False
｣,
    ｢sub f { fail "a" }; try { my @a = grep { f() // 1 }, 1, 2; say @a.raku; Nil }; say $!.defined｣
        => ｢[1, 2]
False
｣,
    ｢sub f { fail "a" }; try { my @a = grep { !f() }, 1, 2; say @a.raku; Nil }; say $!.defined｣
        => ｢[1, 2]
False
｣,
    ｢sub f { fail "a" }; try { my @a = grep { f() }, 1, 2; say @a.raku; Nil }; say $!.defined｣
        => ｢True
｣,
    ｢sub f { fail "a" }; try { my @a = grep -> $x { f() ?? 1 !! 0 }, 1, 2; say @a.raku; Nil }; say $!.defined｣
        => ｢[]
False
｣,
    ｢sub f { fail "a" }; try { my &c = { f() ?? 1 !! 0 }; say c(); Nil }; say $!.defined｣
        => ｢0
False
｣,
    ｢sub f { fail "a" }; try { my &c = -> { if f() { 1 } else { 0 } }; say c(); Nil }; say $!.defined｣
        => ｢0
False
｣,
    ｢sub f { fail "a" }; try { my &c = -> { f() }; c(); Nil }; say $!.defined｣
        => ｢True
｣,
    ｢sub f { fail "a" }; try { my sub c { f() ?? 1 !! 0 }; say c(); Nil }; say $!.defined｣
        => ｢0
False
｣,
    ｢sub f { fail "a" }; try { say (if f() { 1 } else { 0 }); Nil }; say $!.defined｣
        => ｢0
False
｣,
    ｢sub f { fail "a" }; try { for 1, 2 { say 5 if f() }; say 3; Nil }; say $!.defined｣
        => ｢3
False
｣,
    ｢sub f { fail "a" }; try { for 1, 2 { next unless f(); say 5 }; say 3; Nil }; say $!.defined｣
        => ｢3
False
｣,
    ｢sub f { fail "a" }; try { say 1 if f() || 0; say 3; Nil }; say $!.defined｣
        => ｢3
False
｣,
    ｢sub f { fail "a" }; try { my $x = f() || f() || 3; say $x; Nil }; say $!.defined｣
        => ｢True
｣,
    ｢sub f { fail "a" }; try { my $x = f() // f() // 3; say $x; Nil }; say $!.defined｣
        => ｢True
｣,
    ｢sub f { fail "a" }; try { my $x = f(); 3 }; say $!.defined｣
        => ｢True
｣,
    ｢sub f { fail "a" }; try { my $x; $x //= f(); 3 }; say $!.defined｣
        => ｢True
｣,
    ｢sub f { fail "a" }; try { my $x; $x ||= f(); 3 }; say $!.defined｣
        => ｢True
｣,
    ｢sub f { fail "a" }; try { with f() -> $x { say 1 } else { say 2 }; 3 }; say $!.defined｣
        => ｢True
｣,
    ｢sub f { fail "a" }; try { my $r = do if f() -> $x { 1 } else { say 2; 3 }; say $r; 3 }; say $!.defined｣
        => ｢2
3
False
｣,
    ｢sub f { fail "a" }; try { until f() -> $x { say 1; last }; 3 }; say $!.defined｣
        => ｢1
False
｣,
;

plan +@rows;

for @rows {
    my $proc = run $*EXECUTABLE, '-e', .key, :merge;
    is $proc.out.slurp(:close), .value, .key;
}
