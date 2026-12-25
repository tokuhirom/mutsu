use Test;

# An array, a hash or a routine handed to a block or a raw parameter is the same
# object there (`=:=`).
plan 33;

# The value of `c`, or the name of the exception it throws.
sub e(&c) { my $r = try c(); $! ?? $!.^name !! $r }

is (e({ my @log; my @a = 1, 2; my &c = { $_ =:= @a }; @log.push((c(@a)).gist); @log.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @log; my @a = 1, 2; my &d = -> \x { x =:= @a }; @log.push((d(@a)).gist); @log.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @log; my @a = 1, 2; @log.push((@a.tree([{ $_ =:= @a ?? 1 !! 0 }])).gist); @log.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @log; my @a = 1, 2; sub f(\x) { x =:= @a }; @log.push((f(@a)).gist); @log.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @log; my @a = 1, 2; sub f(@x) { @x =:= @a }; @log.push((f(@a)).gist); @log.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @log; my @a = 1, 2; sub f($x) { $x =:= @a }; @log.push((f(@a)).gist); @log.join("|") })).raku,
    Q｢"False"｣;
is (e({ my @log; my %a = 1, 2; my &c = { $_ =:= %a }; @log.push((c(%a)).gist); @log.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @log; my %a = 1, 2; my &c = -> %x { %x =:= %a }; @log.push((c(%a)).gist); @log.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @log; my %a = 1, 2; my &c = -> $x { $x =:= %a }; @log.push((c(%a)).gist); @log.join("|") })).raku,
    Q｢"False"｣;
is (e({ my @log; my @a = 1, 2; my &c = { $^x =:= @a }; @log.push((c(@a)).gist); @log.join("|") })).raku,
    Q｢"False"｣;
is (e({ my @log; my @a = 1, 2; my &c = { @_[0] =:= @a }; @log.push((c(@a)).gist); @log.join("|") })).raku,
    Q｢"False"｣;
is (e({ my @log; my @a = 1, 2; for (@a,) { @log.push(($_ =:= @a).gist) }; @log.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @log; my @a = 1, 2; for (@a,) -> \x { @log.push((x =:= @a).gist) }; @log.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @log; my @a = 1, 2; for (@a,) -> $x { @log.push(($x =:= @a).gist) }; @log.join("|") })).raku,
    Q｢"False"｣;
is (e({ my @log; my @a = 1, 2; @log.push(((@a,).map({ $_ =:= @a })).gist); @log.join("|") })).raku,
    Q｢"(True)"｣;
is (e({ my @log; my @a = 1, 2; my &c = -> $x is raw { $x =:= @a }; @log.push((c(@a)).gist); @log.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @log; my @a = 1, 2; my &c = -> $x is rw { $x =:= @a }; @log.push((c(@a)).gist); @log.join("|") })).raku,
    Q｢"X::Parameter::RW"｣;
is (e({ my @log; my @a = 1, 2; my \x = @a; @log.push((x =:= @a).gist); my &c = { x =:= $_ }; @log.push((c(@a)).gist); @log.join("|") })).raku,
    Q｢"True|True"｣;
is (e({ my @log; my @a = 1, 2; my $r = @a; @log.push(($r =:= @a).gist); my $q := @a; @log.push(($q =:= @a).gist); my &c = { $q =:= $_ }; @log.push((c(@a)).gist); @log.join("|") })).raku,
    Q｢"False|True|True"｣;
is (e({ my @log; my @a = 1, 2; my @b = 1, 2; my &c = { $_ =:= @a }; @log.push((c(@b)).gist); @log.join("|") })).raku,
    Q｢"False"｣;
is (e({ my @log; my @a = 1, 2; my &c = { $_ =:= @a }; @log.push((c([1, 2])).gist); @log.push((c(@a.List)).gist); @log.join("|") })).raku,
    Q｢"False|False"｣;
is (e({ my @log; my @a = 1, 2; my &c = { @a =:= $_ }; @log.push((c(@a)).gist); @log.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @log; my @a = 1, 2; my &c = { my $z := $_; $z =:= @a }; @log.push((c(@a)).gist); @log.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @log; my $l = (1, 2); my &c = { $_ =:= $l }; @log.push((c($l)).gist); @log.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @log; my @a = 1, 2; my $m = method (\x:) { x =:= @a }; @log.push((@a.$m).gist); @log.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @log; my @a = 1, 2; my $m = method { self =:= @a }; @log.push((@a.$m).gist); @log.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @log; my @a = 1, 2; my &c = -> *@x { @x =:= @a }; @log.push((c(@a)).gist); @log.join("|") })).raku,
    Q｢"False"｣;
is (e({ my @log; my @a = 1, 2; my &c = -> |x { x[0] =:= @a }; @log.push((c(@a)).gist); @log.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @log; my @a = 1, 2; my &c = -> \x { my &d = -> \y { y =:= @a }; d(x) }; @log.push((c(@a)).gist); @log.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @log; my @a = 1, 2; given @a { @log.push(($_ =:= @a).gist) }; with @a { @log.push(($_ =:= @a).gist) }; with @a -> \x { @log.push((x =:= @a).gist) }; @log.join("|") })).raku,
    Q｢"True|True|True"｣;
is (e({ my @log; my @a = 1, 2; @log.push((@a.first({ $_ =:= @a }).defined).gist); @log.push(((@a, 3).first({ $_ =:= @a })).gist); @log.join("|") })).raku,
    Q｢"False|[1 2]"｣;
is (e({ my @log; my @a = 1, 2; my &c = { !($_ =:= @a) }; @log.push((c(@a)).gist); my &d = { $_ !=:= @a }; @log.push((d(@a)).gist); @log.join("|") })).raku,
    Q｢"False|False"｣;
is (e({ my @log; my &g = sub { }; my &c = { $_ =:= &g }; @log.push((c(&g)).gist); my &d = -> \x { x =:= &g }; @log.push((d(&g)).gist); @log.join("|") })).raku,
    Q｢"True|True"｣;
