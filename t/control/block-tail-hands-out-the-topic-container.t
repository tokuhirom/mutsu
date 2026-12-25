use Test;

# A block's tail in parentheses, a conditional or `do` hands back the
# container, and a topic keeps the type of its variable (#24129, #24130).
plan 59;

# The value of `c`, or the name of the exception it throws.
sub e(&c) { my $r = try c(); $! ?? $!.^name !! $r }

is (e({ my @o; my $v = 1; my &b = { ($_) }; my $r := b($v); $r = 6; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"6"｣;
is (e({ my @o; my $v = 1; my &c = { $_ ?? $_ !! 0 }; my $r := c($v); $r = 7; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my $v = 1; my &c = { $_ ?? ($_) !! 0 }; c($v) = 7; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my $v = 1; my &c = { 0 || $_ }; my $r := c($v); $r = 7; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my $v = 1; my &c = { $_ && $_ }; my $r := c($v); $r = 7; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my $v = 1; my &c = { $_ // 5 }; my $r := c($v); $r = 7; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my $v = 1; my &c = { if 1 { $_ } }; my $r := c($v); $r = 7; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my $v = 1; my &c = { do { $_ } }; my $r := c($v); $r = 7; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my $v = 1; my &c = { (($_)) }; c($v)++; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"2"｣;
is (e({ my @o; my @a = 1,2; .($_) = 9 for { ($_) }; my &c = { ($_) }; c(@a[0]) = 9; @o.push: (@a).gist;; @o.join("|") })).raku,
    Q｢"X::Assignment::RO"｣;
is (e({ my @o; my @a = 1,2; my @r := @a.map({ ($_) }).List; @r[0] = 9; @o.push: (@a).gist;; @o.join("|") })).raku,
    Q｢"[9 2]"｣;
is (e({ my @o; my @a = 1,2; my @r := @a.map({ $_ ?? $_ !! 0 }).List; @r[0] = 9; @o.push: (@a).gist;; @o.join("|") })).raku,
    Q｢"[9 2]"｣;
is (e({ my @o; my $v = 1; my &c = { my $y = 2; ($_) }; c($v) = 7; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my $v = 1; my &c = { ($_, 1) }; c($v)[0] = 7; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my $v = 1; my &c = { $_ = 3; ($_) }; c($v) = 7; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my $v = 1; my &c = -> $_ is rw { ($_) }; c($v) = 7; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my $v = 1; my &c = -> \x { (x) }; c($v) = 7; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my $v = 1; my &c = -> \x { x ?? x !! 1 }; c($v) = 7; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; given 5 { my &c = { ($_) }; c() = 7; @o.push: ($_).gist; }; CATCH { default { @o.push: (.message).gist; } }; @o.join("|") })).raku,
    Q｢Any｣;
is (e({ my @o; my $x = 5; given $x { my &c = -> { ($_) }; c() = 7; @o.push: ($_).gist; }; @o.push: ($x).gist;; @o.join("|") })).raku,
    Q｢"7|7"｣;
is (e({ my @o; my $x = 5; my &c = { ($x) }; c() = 7; @o.push: ($x).gist; my &d = { $x ?? $x !! 1 }; d() = 8; @o.push: ($x).gist;; @o.join("|") })).raku,
    Q｢"7|8"｣;
is (e({ my @o; my &c = { ($_) }; c(5) = 7; CATCH { default { @o.push: (.message).gist; } }; @o.join("|") })).raku,
    Q｢Any｣;
is (e({ my @o; my &c = { $_ ?? $_ !! 2 }; my $r := c(5); $r = 3; CATCH { default { @o.push: (.message).gist; } }; @o.join("|") })).raku,
    Q｢Any｣;
is (e({ my @o; my $v = [1,2]; my &c = { ($_) }; c($v) = 7; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my $v = 1; my &c = { with $_ { $_ } }; c($v) = 7; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my $v = 1; my &c = -> \x { x }; c($v) = 7; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my $x = 5; given $x { my &c = -> { $_ }; c() = 7; @o.push: ($_).gist; }; @o.push: ($x).gist;; @o.join("|") })).raku,
    Q｢"7|7"｣;
is (e({ my @o; my &c = { $_ }; c(5) = 7; CATCH { default { @o.push: (.message).gist; } }; @o.join("|") })).raku,
    Q｢Any｣;
is (e({ my @o; my $v = [1,2]; my &c = { $_ }; c($v) = 7; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my $v = [1,2]; my &c = -> \x { x }; c($v) = 7; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my $v = [1,2]; my &c = -> \x { x }; my $r := c($v);  $r = 7; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my $v = [1,2]; my &c = { $_ }; my $r := c($v);  $r = 7; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my &c = { $_ = 7 }; c(5); CATCH { default { @o.push: (.message).gist; } }; @o.join("|") })).raku,
    Q｢Any｣;
is (e({ my @o; my $v = [1,2]; sub f(\x) is raw { x }; f($v) = 7; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my $v = [1,2]; sub f($x is rw) is rw { $x }; f($v) = 7; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my $v = [1,2]; my &f = { $v }; f() = 7; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my $v = {a => 1}; sub f(\x) is raw { x }; f($v) = 7; @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my @v = 1,2; sub f(\x) is raw { x }; f(@v) = 7; @o.push: (@v).gist;; @o.join("|") })).raku,
    Q｢"[7]"｣;
is (e({ my @o; my @v = 1,2; my &f = { $_ }; f(@v) = 7; @o.push: (@v).gist;; @o.join("|") })).raku,
    Q｢"[7]"｣;
is (e({ my @o; my &c = { $_++ }; c(5); CATCH { default { @o.push: (.^name).gist; } }; @o.join("|") })).raku,
    Q｢Any｣;
is (e({ my @o; my &c = { $_ }; my $r := c(5); $r = 3; CATCH { default { @o.push: (.message).gist; } }; @o.join("|") })).raku,
    Q｢Any｣;
is (e({ my @o; my @a = [1,2],3; my &c = { $_ }; c(@a[0]) = 7; @o.push: (@a).gist;; @o.join("|") })).raku,
    Q｢"[7 3]"｣;
is (e({ my @o; my $x = 5; given $x { my &c = -> { $_ = 7 }; c(); @o.push: ($_).gist; }; @o.push: ($x).gist;; @o.join("|") })).raku,
    Q｢"7|7"｣;
is (e({ my @o; my $x = 5; given $x { my $r := $_; $r = 8; @o.push: ($_).gist; }; @o.push: ($x).gist;; @o.join("|") })).raku,
    Q｢"8|8"｣;
is (e({ my @o; my $x = 5; for $x { my &c = -> { $_ }; c() = 7; @o.push: ($_).gist; }; @o.push: ($x).gist;; @o.join("|") })).raku,
    Q｢"7|7"｣;
is (e({ my @o; $_ = 5; my &c = -> { $_ }; c() = 7; @o.push: ($_).gist;; @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; sub i(Int $_ is copy) { my $k := $_; $k = 'x' }; i(1); @o.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @o; sub i(Int $_ is copy) { my $k := $_; $k = 3; @o.push: ($_).gist; }; i(1); @o.join("|") })).raku,
    Q｢"3"｣;
is (e({ my @o; my $v = 1; sub i(Int $_ is rw) { my $k := $_; $k = 'x' }; i($v); @o.push: ($v).gist;; @o.join("|") })).raku,
    Q｢"x"｣;
is (e({ my @o; my &i = -> Int $_ is copy { my $k := $_; $k = 'x' }; i(1); @o.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @o; my $x = 1; my @a; my $r = { my @l := ($x, 2); @l[0]++; @l }(); @o.push: ($x, $r).gist;; @o.join("|") })).raku,
    Q｢"(2 (2 2))"｣;
is (e({ my @o; sub i(Int $_ is copy) { for $_ { $_ = 'x' } }; i(1); @o.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @o; sub i(Int $_ is copy) { given $_ { $_ = 'x' } }; i(1); @o.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @o; sub i(Int $_ is copy) { my &f = { $_ }; f($_) = 'x' }; i(1); @o.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @o; sub i(Int $_ is copy) { sub g($z is rw) { $z = 'x' }; g($_) }; i(1); @o.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @o; class RowTY11 { method m(Int $_ is copy) { my $k := $_; $k = 'x' } }; RowTY11.m(1); @o.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @o; sub i(Int $_ is copy) { my @l := ($_, 1); @l[0] = 'x' }; i(1); @o.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @o; sub i(Int $_ is copy) { my $k := $_; $_ = 4; @o.push: ($k).gist; $k = Nil; @o.push: ($_).gist; }; i(1); @o.join("|") })).raku,
    Q｢"4|(Int)"｣;
is (e({ my @o; sub i(Int $_ is copy where * > 0) { my $k := $_; $k = -1 }; i(1); @o.join("|") })).raku,
    Q｢""｣;
