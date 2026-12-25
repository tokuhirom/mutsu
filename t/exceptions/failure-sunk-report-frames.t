use Test;

# What an unhandled Failure prints, and `do repeat` as a value.
# Each row is a program and everything it prints, the errors included.

my @rows =
    ｢sub f { fail "a" }; my $x = f(); say +$x｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; say +f()｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; my $x = f(); say -$x｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; my $x = f(); say ^$x｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; my $x = f(); say $x.Numeric｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; my $x = f(); say $x.Int｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; my $x = f(); say $x.Num｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; my $x = f(); say +^$x｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; my $x = f(); say +($x, 1)｣
        => ｢2
｣,
    ｢sub f { fail "a" }; my $x = f(); $x++; say $x.raku｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; my $x = f(); say $x + 1｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; my $x = f(); say 1 + $x｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; my $x = f(); say 1..$x｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; my $x = f(); say $x == 1｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; my $x = f(); say $x eq 1｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; my $x = f(); say $x xx 2｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; my $x = f(); say 2 xx $x｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; my $x = f(); say $x <=> 1｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; my $x = f(); say $x max 1｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; my $x = f(); say sqrt $x｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; my $x = f(); say abs $x｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; my $x = f(); say $x.abs｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; my $x = f(); say $x.elems｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; my $x = f(); $x.so; say +$x｣
        => ｢NaN
｣,
    ｢sub f { fail "a" }; my $x = f(); $x.so; say -$x｣
        => ｢NaN
｣,
    ｢sub f { fail "a" }; my $x = f(); $x.so; say $x + 1｣
        => ｢NaN
｣,
    ｢sub f { fail "a" }; my $x = f(); $x.so; say ~$x｣
        => ｢(HANDLED) a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; my $x = f(); $x.so; say "$x"｣
        => ｢(HANDLED) a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; my $x = f(); $x.so; say $x ~ "b"｣
        => ｢(HANDLED) a
  in sub f at -e line 1
  in block <unit> at -e line 1
b
｣,
    ｢sub f { fail "a" }; my $x = f(); $x.so; say $x eq "a"｣
        => ｢False
｣,
    ｢sub f { fail "a" }; my $x = f(); $x.so; say $x.Str｣
        => ｢(HANDLED) a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; my $x = f(); $x.so; say [$x].Str｣
        => ｢(HANDLED) a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { fail "a" }; my @x = do repeat { 4 } while 0; say @x.raku｣
        => ｢[4]
｣,
    ｢sub f { fail "a" }; my $i = 0; my @x = do repeat { $i } while $i++ < 2; say @x.raku｣
        => ｢[0, 1, 2]
｣,
    ｢sub f { fail "a" }; my $i = 0; my @x = do loop (;$i < 2;$i++) { $i }; say @x.raku｣
        => ｢[0, 1]
｣,
    ｢sub f { fail "a" }; say do { repeat { 4 } while 0 }｣
        => ｢Nil
｣,
    ｢my $i = 0; my @x = (repeat { $i } while $i++ < 2); say @x.raku｣
        => ｢[0, 1, 2]
｣,
    ｢my $i = 0; my @x = do repeat { $i } until $i++ > 2; say @x.raku｣
        => ｢[0, 1, 2, 3]
｣,
    ｢my $i = 0; my @x = do repeat while $i++ < 2 { $i }; say @x.raku｣
        => ｢[0, 1, 2]
｣,
    ｢my $i = 0; my @x = do repeat { next if $i == 1; $i } while $i++ < 3; say @x.raku｣
        => ｢[0, 2, 3]
｣,
    ｢my $i = 0; my @x = do repeat { last if $i == 2; $i } while $i++ < 3; say @x.raku｣
        => ｢[0, 1]
｣,
    ｢my $i = 0; sub f { repeat { $i } while $i++ < 2 }; say f().raku｣
        => ｢Nil
｣,
    ｢my $i = 0; my $s = do repeat { $i } while $i++ < 2; say $s.^name｣
        => ｢Seq
｣,
    ｢my $i = 0; my @x = do repeat -> $c { $c.raku } while $i++ < 2; say @x.raku｣
        => ｢["Mu", "Bool::True", "Bool::True"]
｣,
    ｢sub f { fail "a" }; if 1 { f(); }; say 1｣
        => ｢a
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢try { die "x" }; say "$!"; print $!.gist｣
        => ｢x
x
  in block <unit> at -e line 1
｣,
;

plan +@rows;

for @rows {
    my $proc = run $*EXECUTABLE, '-e', .key, :merge;
    is $proc.out.slurp(:close), .value, .key;
}
