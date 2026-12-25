use Test;

# A failed type check that got a Failure reports the earlier failure first.
# Each row is a program and everything it prints, the errors included.

my @rows =
    ｢sub s { fail "bad" }; my Int $x = s()｣
        => ｢Earlier failure:
 bad
  in sub s at -e line 1
  in block <unit> at -e line 1

Final error:
 Type check failed in assignment to $x; expected Int but got Failure (Failure.new(exceptio...)
  in block <unit> at -e line 1

｣,
    ｢sub s { fail "bad" }; my Int $x = 3; $x = s()｣
        => ｢Earlier failure:
 bad
  in sub s at -e line 1
  in block <unit> at -e line 1

Final error:
 Type check failed in assignment to $x; expected Int but got Failure (Failure.new(exceptio...)
  in block <unit> at -e line 1

｣,
    ｢sub s { fail "bad" }; my Int @x = s()｣
        => ｢Earlier failure:
 bad
  in sub s at -e line 1
  in block <unit> at -e line 1

Final error:
 Type check failed for an element of @x; expected Int but got Failure (Failure.new(exceptio...)
  in block <unit> at -e line 1

｣,
    ｢sub s { fail "bad" }; my Int @x; @x[0] = s()｣
        => ｢Earlier failure:
 bad
  in sub s at -e line 1
  in block <unit> at -e line 1

Final error:
 Type check failed for an element of @x; expected Int but got Failure (Failure.new(exceptio...)
  in block <unit> at -e line 1

｣,
    ｢sub s { fail "bad" }; my Int %x; %x<a> = s()｣
        => ｢Earlier failure:
 bad
  in sub s at -e line 1
  in block <unit> at -e line 1

Final error:
 Type check failed for an element of %x; expected Int but got Failure (Failure.new(exceptio...)
  in block <unit> at -e line 1

｣,
    ｢sub s { fail "bad" }; my Int %x = a => s()｣
        => ｢Earlier failure:
 bad
  in sub s at -e line 1
  in block <unit> at -e line 1

Final error:
 Type check failed for an element of %x; expected Int but got Failure (Failure.new(exceptio...)
  in block <unit> at -e line 1

｣,
    ｢sub s { fail "bad" }; sub g(Int $p) { }; g(s())｣
        => ｢Earlier failure:
 bad
  in sub s at -e line 1
  in block <unit> at -e line 1

Final error:
 Type check failed in binding to parameter '$p'; expected Int but got Failure (Failure.new(exceptio...)
  in sub g at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub s { fail "bad" }; class A { has Int $.p }; A.new(p => s())｣
        => ｢Earlier failure:
 bad
  in sub s at -e line 1
  in block <unit> at -e line 1

Final error:
 Type check failed in assignment to $!p; expected Int but got Failure (Failure.new(exceptio...)
  in block <unit> at -e line 1

｣,
    ｢sub s { fail "bad" }; class A { has Int $.p is rw }; A.new.p = s()｣
        => ｢Earlier failure:
 bad
  in sub s at -e line 1
  in block <unit> at -e line 1

Final error:
 Type check failed in assignment to $!p; expected Int but got Failure (Failure.new(exceptio...)
  in block <unit> at -e line 1

｣,
    ｢sub s { fail "bad" }; my Int $x := s()｣
        => ｢Earlier failure:
 bad
  in sub s at -e line 1
  in block <unit> at -e line 1

Final error:
 Type check failed in binding; expected Int but got Failure (Failure.new(exceptio...)
  in block <unit> at -e line 1

｣,
    ｢sub s { fail "bad" }; sub g(--> Int) { s() }; g()｣
        => ｢bad
  in sub s at -e line 1
  in sub g at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub s { fail "bad" }; my int $x = s()｣
        => ｢This type cannot unbox to a native integer: P6opaque, Failure
  in block <unit> at -e line 1

｣,
    ｢sub s { fail "bad" }; my Str $x = s()｣
        => ｢Earlier failure:
 bad
  in sub s at -e line 1
  in block <unit> at -e line 1

Final error:
 Type check failed in assignment to $x; expected Str but got Failure (Failure.new(exceptio...)
  in block <unit> at -e line 1

｣,
    ｢sub s { fail "bad" }; try { my Int $x = s() }; print $!.^name, $!.message.raku｣
        => ｢X::AdHoc"bad"｣,
    ｢sub s { fail "bad" }; my $r = s(); try { my Int $x = $r }; print $!.^name, $!.message.raku, $!.got.^name｣
        => ｢X::TypeCheck::Assignment"Earlier failure:\n bad\n  in sub s at -e line 1\n  in block <unit> at -e line 1\n\nFinal error:\n Type check failed in assignment to \$x; expected Int but got Failure (Failure.new(exceptio...)"Failure｣,
    ｢sub s { fail "bad" }; my $r = s(); try my Int $x = $r; print $!.^name, $!.message.raku, $!.symbol, $!.expected.raku｣
        => ｢X::TypeCheck::Assignment"Earlier failure:\n bad\n  in sub s at -e line 1\n  in block <unit> at -e line 1\n\nFinal error:\n Type check failed in assignment to \$x; expected Int but got Failure (Failure.new(exceptio...)"$xInt｣,
    ｢sub s { fail "bad" }; my $r = s(); sub g(Int $p) { }; try g($r); print $!.^name, $!.message.raku｣
        => ｢X::TypeCheck::Binding::Parameter"Earlier failure:\n bad\n  in sub s at -e line 1\n  in block <unit> at -e line 1\n\nFinal error:\n Type check failed in binding to parameter '\$p'; expected Int but got Failure (Failure.new(exceptio...)"｣,
    ｢sub s { fail "bad" }; my $r = s(); my Int @x; try @x[0] = $r; print $!.^name, $!.message.raku｣
        => ｢X::TypeCheck::Assignment"Earlier failure:\n bad\n  in sub s at -e line 1\n  in block <unit> at -e line 1\n\nFinal error:\n Type check failed for an element of \@x; expected Int but got Failure (Failure.new(exceptio...)"｣,
    ｢sub s { fail "bad" }; my $r = s(); my Int @x; try @x.push($r); print $!.^name, $!.message.raku｣
        => ｢X::TypeCheck::Assignment"Earlier failure:\n bad\n  in sub s at -e line 1\n  in block <unit> at -e line 1\n\nFinal error:\n Type check failed for an element of \@x; expected Int but got Failure (Failure.new(exceptio...)"｣,
    ｢sub s { fail "bad" }; my $r = s(); try my Int @x = $r; print $!.^name, $!.message.raku｣
        => ｢X::TypeCheck::Assignment"Earlier failure:\n bad\n  in sub s at -e line 1\n  in block <unit> at -e line 1\n\nFinal error:\n Type check failed for an element of \@x; expected Int but got Failure (Failure.new(exceptio...)"｣,
    ｢sub s { fail "bad" }; my $r = s(); class A { has Int $.p }; try A.new(p => $r); print $!.^name, $!.message.raku｣
        => ｢X::TypeCheck::Assignment"Earlier failure:\n bad\n  in sub s at -e line 1\n  in block <unit> at -e line 1\n\nFinal error:\n Type check failed in assignment to \$!p; expected Int but got Failure (Failure.new(exceptio...)"｣,
    ｢sub s { fail "bad" }; my $r = s(); sub g(--> Int) { $r }; my $v = g(); print $v.^name; $v.so｣
        => ｢Failure｣,
    ｢sub s { fail "bad" }; my $r = s(); subset E of Int where * > 3; try my E $x = $r; print $!.^name, $!.message.raku｣
        => ｢X::TypeCheck::Assignment"Earlier failure:\n bad\n  in sub s at -e line 1\n  in block <unit> at -e line 1\n\nFinal error:\n Type check failed in assignment to \$x; expected E but got Failure (Failure.new(exceptio...)"｣,
    ｢sub s { fail "bad" }; my $r = s(); $r.so; try my Int $x = $r; print $!.^name, $!.message.raku｣
        => ｢X::TypeCheck::Assignment"Earlier failure:\n (HANDLED) bad\n  in sub s at -e line 1\n  in block <unit> at -e line 1\n\nFinal error:\n Type check failed in assignment to \$x; expected Int but got Failure (\&CORE::infix:<orelse...)"｣,
    ｢my $r = Failure.new("h"); try my Int $x = $r; print $!.^name, $!.message.raku｣
        => ｢X::TypeCheck::Assignment"Earlier failure:\n h\n\nFinal error:\n Type check failed in assignment to \$x; expected Int but got Failure (Failure.new(exceptio...)"｣,
    ｢sub s { fail "bad" }; my @x := Array[Int].new(s()); print 3｣
        => ｢Earlier failure:
 bad
  in sub s at -e line 1
  in block <unit> at -e line 1

Final error:
 Type check failed in assignment; expected Int but got Failure (Failure.new(exceptio...)
  in block <unit> at -e line 1

｣,
    ｢sub s { fail "bad" }; my $r = s(); my &f = -> Int $p { }; try f($r); print $!.^name, $!.message.raku｣
        => ｢X::TypeCheck::Binding::Parameter"Earlier failure:\n bad\n  in sub s at -e line 1\n  in block <unit> at -e line 1\n\nFinal error:\n Type check failed in binding to parameter '\$p'; expected Int but got Failure (Failure.new(exceptio...)"｣,
    ｢sub s { fail "bad" }; my $r = s(); my %h := Map.new; my Int:D $x = 3; try $x = $r; print $!.^name, $!.message.raku｣
        => ｢X::TypeCheck::Assignment"Earlier failure:\n bad\n  in sub s at -e line 1\n  in block <unit> at -e line 1\n\nFinal error:\n Type check failed in assignment to \$x; expected Int:D but got Failure (Failure.new(exceptio...)"｣,
;

plan +@rows;

for @rows {
    my $proc = run $*EXECUTABLE, '-e', .key, :merge;
    is $proc.out.slurp(:close), .value, .key;
}
