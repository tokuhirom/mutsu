use v6;
use Test;

# `$_ := $y` in a `do`, `try` or value-position `if` block binds the block's own
# topic: the enclosing `$_` is back when the block ends (#23694).

plan 45;

is-deeply ({ sub f($y) { $_ = 1; try { $_ := $y }; $_ }; f(5) })().item.raku, q｢1｣, q｢sub f($y) { $_ = 1; try { $_ := $y }; $_ }; f(5)｣;
is-deeply ({ sub f($y) { $_ = 1; { $_ := $y }; $_ }; f(5) })().item.raku, q｢1｣, q｢sub f($y) { $_ = 1; { $_ := $y }; $_ }; f(5)｣;
is-deeply ({ sub f($y) { $_ = 1; if 1 { $_ := $y }; $_ }; f(5) })().item.raku, q｢1｣, q｢sub f($y) { $_ = 1; if 1 { $_ := $y }; $_ }; f(5)｣;
is-deeply ({ sub f($y) { $_ = 1; do { $_ := $y }; $_ }; f(5) })().item.raku, q｢1｣, q｢sub f($y) { $_ = 1; do { $_ := $y }; $_ }; f(5)｣;
is-deeply ({ sub f($y) { $_ = 1; $_ := $y; $_ }; f(5) })().item.raku, q｢5｣, q｢sub f($y) { $_ = 1; $_ := $y; $_ }; f(5)｣;
is-deeply ({ sub f($y) { $_ = 1; { $_ := $y }; $_ = 3; $_ }; f(5) })().item.raku, q｢3｣, q｢sub f($y) { $_ = 1; { $_ := $y }; $_ = 3; $_ }; f(5)｣;
is-deeply ({ sub f($y) { $_ = 1; try { $_ := $y }; $_ = 3; $_ }; f(5) })().item.raku, q｢3｣, q｢sub f($y) { $_ = 1; try { $_ := $y }; $_ = 3; $_ }; f(5)｣;
is-deeply ({ my $y = 5; $_ = 1; try { $_ := $y }; $_ })().item.raku, q｢1｣, q｢my $y = 5; $_ = 1; try { $_ := $y }; $_｣;
is-deeply ({ my $y = 5; $_ = 1; try { $_ := $y; $_ = 6 }; "$_ $y" })().item.raku, q｢"1 6"｣, q｢my $y = 5; $_ = 1; try { $_ := $y; $_ = 6 }; "$_ $y"｣;
is-deeply ({ my $y = 5; $_ = 1; { $_ := $y; $_ = 6 }; "$_ $y" })().item.raku, q｢"1 6"｣, q｢my $y = 5; $_ = 1; { $_ := $y; $_ = 6 }; "$_ $y"｣;
is-deeply ({ my $y = 5; $_ = 1; try { $_ = 6 }; "$_ $y" })().item.raku, q｢"6 5"｣, q｢my $y = 5; $_ = 1; try { $_ = 6 }; "$_ $y"｣;
is-deeply ({ sub f($y) { $_ = 1; try { $_ := $y; $_ = 3; CATCH { default { } } }; $_ }; f(5) })().item.raku, q｢1｣, q｢sub f($y) { $_ = 1; try { $_ := $y; $_ = 3; CATCH { default { } } }; $_ }; f(5)｣;
is-deeply ({ sub f($y) { $_ = 1; for 1 { $_ := $y }; $_ }; f(5) })().item.raku, q｢1｣, q｢sub f($y) { $_ = 1; for 1 { $_ := $y }; $_ }; f(5)｣;
is-deeply ({ sub f($y) { $_ = 1; given 2 { $_ := $y; }; $_ }; f(5) })().item.raku, q｢1｣, q｢sub f($y) { $_ = 1; given 2 { $_ := $y; }; $_ }; f(5)｣;
is-deeply ({ my $r; for 1,2 { try { $_ := 7 }; $r ~= $_ }; $r })().item.raku, q｢"12"｣, q｢my $r; for 1,2 { try { $_ := 7 }; $r ~= $_ }; $r｣;
is-deeply ({ my $r; given 3 { try { $_ := 7 }; $r = $_ }; $r })().item.raku, q｢3｣, q｢my $r; given 3 { try { $_ := 7 }; $r = $_ }; $r｣;
is-deeply ({ my $r; given 3 { { $_ := 7 }; $r = $_ }; $r })().item.raku, q｢3｣, q｢my $r; given 3 { { $_ := 7 }; $r = $_ }; $r｣;
is-deeply ({ sub f($y) { $_ = 1; my $v = try { $_ := $y; $_ + 1 }; "$v $_" }; f(5) })().item.raku, q｢"6 1"｣, q｢sub f($y) { $_ = 1; my $v = try { $_ := $y; $_ + 1 }; "$v $_" }; f(5)｣;
is-deeply ({ sub f($y) { $_ = 1; my $v = do { $_ := $y; $_ + 1 }; "$v $_" }; f(5) })().item.raku, q｢"6 1"｣, q｢sub f($y) { $_ = 1; my $v = do { $_ := $y; $_ + 1 }; "$v $_" }; f(5)｣;
is-deeply ({ sub f($y) { $_ = 1; my @v = do { $_ := $y; ($_, 2) }; "@v[] $_" }; f(5) })().item.raku, q｢"5 2 1"｣, q｢sub f($y) { $_ = 1; my @v = do { $_ := $y; ($_, 2) }; "@v[] $_" }; f(5)｣;
is-deeply ({ sub f($y) { $_ = 1; my $v = try { $_ := $y; die "x"; 3 }; "{$v.defined} $_ {$!.message}" }; f(5) })().item.raku, q｢"False 1 x"｣, q｢sub f($y) { $_ = 1; my $v = try { $_ := $y; die "x"; 3 }; "{$v.defined} $_ {$!.message}" }; f(5)｣;
is-deeply ({ sub f($y) { $_ = 1; try { $_ := $y; return $_ }; 9 }; f(5) })().item.raku, q｢5｣, q｢sub f($y) { $_ = 1; try { $_ := $y; return $_ }; 9 }; f(5)｣;
is-deeply ({ my $r; for 1,2 { try { $_ := 7; next }; $r ~= "x" }; $r })().item.raku, q｢Any｣, q｢my $r; for 1,2 { try { $_ := 7; next }; $r ~= "x" }; $r｣;
is-deeply ({ my $r; for 1,2 { try { $_ := 7; next if $_ == 7 }; $r ~= "x" }; for 3 { $r ~= $_ }; $r })().item.raku, q｢"3"｣, q｢my $r; for 1,2 { try { $_ := 7; next if $_ == 7 }; $r ~= "x" }; for 3 { $r ~= $_ }; $r｣;
is-deeply ({ sub f($y) { $_ = 1; my $v = try { $_ := $y; if $_ > 3 { "big" } else { "small" } }; "$v $_" }; f(5) })().item.raku, q｢"big 1"｣, q｢sub f($y) { $_ = 1; my $v = try { $_ := $y; if $_ > 3 { "big" } else { "small" } }; "$v $_" }; f(5)｣;
is-deeply ({ sub f($y) { $_ = 1; do { my $z = 4; $_ := $y; $z + $_ } }; f(5) })().item.raku, q｢9｣, q｢sub f($y) { $_ = 1; do { my $z = 4; $_ := $y; $z + $_ } }; f(5)｣;
is-deeply ({ my $k = 0; sub f($y) { $_ = 1; try { $_ := $y; $k = $_ }; $_ = $k + 1; $_ }; f(5) })().item.raku, q｢6｣, q｢my $k = 0; sub f($y) { $_ = 1; try { $_ := $y; $k = $_ }; $_ = $k + 1; $_ }; f(5)｣;
is-deeply ({ my $v = do { $_ := 3; $_ } + 1; $v })().item.raku, q｢4｣, q｢my $v = do { $_ := 3; $_ } + 1; $v｣;
is-deeply ({ my $x = 1; my $v := do { $_ := $x; $_ }; $v = 4; $x })().item.raku, q｢4｣, q｢my $x = 1; my $v := do { $_ := $x; $_ }; $v = 4; $x｣;
is-deeply ({ $_ = 1; my $s = (try { $_ := 5; $_ }) // 9; "$s $_" })().item.raku, q｢"5 1"｣, q｢$_ = 1; my $s = (try { $_ := 5; $_ }) // 9; "$s $_"｣;
is-deeply ({ $_ = 1; do { $_ = 3; $_ := 5 }; $_ })().item.raku, q｢3｣, q｢$_ = 1; do { $_ = 3; $_ := 5 }; $_｣;
is-deeply ({ $_ = 1; { $_ = 3; $_ := 5 }; $_ })().item.raku, q｢3｣, q｢$_ = 1; { $_ = 3; $_ := 5 }; $_｣;
is-deeply ({ $_ = 1; do { for 1..2 { $_ := 7 }; $_ = 4 }; $_ })().item.raku, q｢4｣, q｢$_ = 1; do { for 1..2 { $_ := 7 }; $_ = 4 }; $_｣;
dies-ok { $_ = 1; my $c = do { $_ := 7; { $_ } }; "$c.() $_" }, q｢$_ = 1; my $c = do { $_ := 7; { $_ } }; "$c.() $_"｣;
is-deeply ({ $_ = 1; my $c = do { $_ := 7; -> { $_ } }; "{$c()} $_" })().item.raku, q｢"7 1"｣, q｢$_ = 1; my $c = do { $_ := 7; -> { $_ } }; "{$c()} $_"｣;
is-deeply ({ my $r = ""; for 1..2 { do { $_ := 7 }; $r ~= $_ }; $r })().item.raku, q｢"12"｣, q｢my $r = ""; for 1..2 { do { $_ := 7 }; $r ~= $_ }; $r｣;
is-deeply ({ my $x = 3; given $x { do { $_ := 7 }; $_ = 9 }; $x })().item.raku, q｢9｣, q｢my $x = 3; given $x { do { $_ := 7 }; $_ = 9 }; $x｣;
is-deeply ({ my $x = 3; given $x { try { $_ := 7 }; $_ = 9 }; $x })().item.raku, q｢9｣, q｢my $x = 3; given $x { try { $_ := 7 }; $_ = 9 }; $x｣;
is-deeply ({ $_ = 1; my $x = "a{ $_ := 7; $_ }b"; "$x $_" })().item.raku, q｢"a7b 1"｣, q｢$_ = 1; my $x = "a{ $_ := 7; $_ }b"; "$x $_"｣;
is-deeply ({ $_ = 1; if True { $_ := 7 }; $_ })().item.raku, q｢1｣, q｢$_ = 1; if True { $_ := 7 }; $_｣;
is-deeply ({ $_ = 1; my $x = do if True { $_ := 7; $_ }; "$x $_" })().item.raku, q｢"7 1"｣, q｢$_ = 1; my $x = do if True { $_ := 7; $_ }; "$x $_"｣;
is-deeply ({ my @a = 1,2; for @a { try { $_ := 7 }; $_++ }; "@a[]" })().item.raku, q｢"2 3"｣, q｢my @a = 1,2; for @a { try { $_ := 7 }; $_++ }; "@a[]"｣;
is-deeply ({ $_ = 1; try { my $z = 5; $_ := $z; LEAVE { $z++ }; $z }; $_ })().item.raku, q｢1｣, q｢$_ = 1; try { my $z = 5; $_ := $z; LEAVE { $z++ }; $z }; $_｣;
is-deeply ({ $_ = 1; try { my $z = 5; $_ := $z; die "k"; CATCH { default { $z = .message } } }; $_ })().item.raku, q｢1｣, q｢$_ = 1; try { my $z = 5; $_ := $z; die "k"; CATCH { default { $z = .message } } }; $_｣;
is-deeply ({ sub f($y) { $_ = 1; do { $_ := $y; CATCH { default { } } }; $_ = 2; $_ }; f(5) })().item.raku, q｢2｣, q｢sub f($y) { $_ = 1; do { $_ := $y; CATCH { default { } } }; $_ = 2; $_ }; f(5)｣;
