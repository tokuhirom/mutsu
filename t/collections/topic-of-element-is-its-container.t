use Test;

# The topic of `given @g[1]` / `with %h<a>` and the raw or rw parameter of `if`,
# `elsif`, `else` and `unless` are the container of the variable or the element. #24058
plan 34;

is (do { my @o; my @g = 1,2; given @g[1] { $_ = 5; @o.push: (@g).gist; }; @o.push: (@g).gist;; @o.join("|") }).raku,
    Q｢"[1 5]|[1 5]"｣;
is (do { my @o; my @g = 1,2; given @g[1] { @g[1] = 7; @o.push: ($_).gist; }; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my @g = 1,2; given @g[1] { my $r := $_; $r = 3; @o.push: ($_, @g).gist; }; @o.push: (@g).gist;; @o.join("|") }).raku,
    Q｢"(3 [1 3])|[1 3]"｣;
is (do { my @o; my @g = 1,2; given @g[5] { @o.push: ($_).gist; $_ = 3; @o.push: (@g).gist; }; @o.push: (@g).gist;; @o.join("|") }).raku,
    Q｢"(Any)|[1 2 (Any) (Any) (Any) 3]|[1 2 (Any) (Any) (Any) 3]"｣;
is (do { my @o; my %h = a => 1; given %h<a> { $_++; @o.push: (%h).gist; %h<a> = 9; @o.push: ($_).gist; }; @o.push: (%h).gist;; @o.join("|") }).raku,
    Q｢"\{a => 2}|9|\{a => 9}"｣;
is (do { my @o; my %h; given %h<a> { @o.push: ($_.raku).gist; }; @o.push: (%h).gist; given %h<b> { $_ = 1 }; @o.push: (%h).gist;; @o.join("|") }).raku,
    Q｢"Any|\{}|\{b => 1}"｣;
is (do { my @o; my @g = 1,2; given @g[1] { @o.push: ($_ =:= @g[1]).gist; }; @o.join("|") }).raku,
    Q｢"True"｣;
is (do { my @o; my @g = 1,2; with @g[1] { @o.push: ($_ =:= @g[1]).gist; $_ = 4; @o.push: (@g).gist; }; @o.join("|") }).raku,
    Q｢"True|[1 4]"｣;
is (do { my @o; my @g = [1,2],3; given @g[0] { .push(4); @o.push: (@g).gist; @o.push: ($_ =:= @g[0]).gist; $_ = 1 }; @o.push: (@g).gist;; @o.join("|") }).raku,
    Q｢"[[1 2 4] 3]|True|[1 3]"｣;
is (do { my @o; my @g = 1,2; my $p; given @g[1] { $p = (a => $_) }; $p.value = 9; @o.push: (@g).gist;; @o.join("|") }).raku,
    Q｢"[1 9]"｣;
is (do { my @o; my @g = 1,2; my @c; given @g[1] { @c.push: -> { $_ } }; @g[1] = 6; @o.push: (@c[0]()).gist;; @o.join("|") }).raku,
    Q｢"6"｣;
is (do { my @o; my @g = 1,2; given @g[1] { @g.push(3); @g.shift; $_ = 9 }; @o.push: (@g).gist;; @o.join("|") }).raku,
    Q｢"[9 3]"｣;
is (do { my @o; my @g = 1,2; given @g[1] { @g = 5,6; $_ = 9 }; @o.push: (@g).gist;; @o.join("|") }).raku,
    Q｢"[5 6]"｣;
is (do { my @o; my @g = 1,2; given @g[1] { sub f(\x) { x = 4 }; f $_; @o.push: ($_, @g).gist; }; @o.join("|") }).raku,
    Q｢"(4 [1 4])"｣;
is (do { my @o; my @g = 1,2; given @g[1] { sub f($x is rw) { $x = 4 }; f $_; @o.push: ($_, @g).gist; }; @o.join("|") }).raku,
    Q｢"(4 [1 4])"｣;
is (do { my @o; my @g = "ab","cd"; given @g[1] { s/c/x/; @o.push: (@g).gist; }; @o.push: (@g).gist;; @o.join("|") }).raku,
    Q｢"[ab xd]|[ab xd]"｣;
is (do { my @o; my Int @g = 1,2; given @g[1] { try { $_ = "a" }; @o.push: ($!.^name).gist; @o.push: (@g).gist; }; @o.join("|") }).raku,
    Q｢"X::TypeCheck::Assignment|[1 2]"｣;
is (do { my @o; my @g = 1,2; if @g[1] -> \w { w = 5 }; @o.push: (@g).gist;; @o.join("|") }).raku,
    Q｢"[1 5]"｣;
is (do { my @o; my @g = 1,2; if @g[1] -> $w is rw { $w = 5 }; @o.push: (@g).gist;; @o.join("|") }).raku,
    Q｢"[1 5]"｣;
is (do { my @o; my $x = 2; if $x -> \w { w = 5 }; @o.push: ($x).gist;; @o.join("|") }).raku,
    Q｢"5"｣;
is (do { my @o; my $x = 0; if $x { } else -> \w { w = 5 }; @o.push: ($x).gist;; @o.join("|") }).raku,
    Q｢"5"｣;
is (do { my @o; my $x = 2; if $x -> \w { @o.push: (w =:= $x).gist; }; @o.join("|") }).raku,
    Q｢"True"｣;
is (do { my @o; my $c = 2; @o.push: (($c =:= any($c, 3)).raku).gist; @o.push: ((2 =:= any(2, 3)).raku).gist; @o.push: ((2 === any(2,3)).raku).gist;; @o.join("|") }).raku,
    Q｢"Bool::False|Bool::False|any(Bool::True, Bool::False)"｣;
is (do { my @o; my @k; @k[2] = 1; my $b = @k[0] =:= @k[0]; @o.push: (@k[0]:exists).gist; @o.push: (@k.raku).gist;; @o.join("|") }).raku,
    Q｢"False|[Any, Any, 1]"｣;
is (do { my @o; my $x = 1; unless $x - 1 -> \w { @o.push: (w).gist; }; my @g = 0,1; unless @g[0] -> \w { w = 7 }; @o.push: (@g).gist;; @o.join("|") }).raku,
    Q｢"0|[7 1]"｣;
is (do { my @o; my @g = 1,2; if 0 { } elsif @g[1] -> \w { w = 5 }; @o.push: (@g).gist;; @o.join("|") }).raku,
    Q｢"[1 5]"｣;
is (do { my @o; my @g = 1,2; if @g[1] <-> $w { $w = 5 }; @o.push: (@g).gist; my %h = a => 1; if %h<a> -> \w { w = 3 }; @o.push: (%h).gist;; @o.join("|") }).raku,
    Q｢"[1 5]|\{a => 3}"｣;
is (do { my @o; if 5 -> \r { try { r = 6 }; @o.push: ($!.message).gist; @o.push: (r + 1).gist; my &f = { r }; @o.push: (f()).gist; }; @o.join("|") }).raku,
    Q｢"Cannot modify an immutable Int (5)|6|5"｣;
is (do { my @o; sub f { my $x = 3; if $x -> \y { return y } }; @o.push: (f()).gist; sub g($n) { if $n -> \y { y * g(y - 1) } else { 1 } }; @o.push: (g(5)).gist;; @o.join("|") }).raku,
    Q｢"3|120"｣;

# A read-only parameter on an element that is not there: run twice, it
# holds the value and creates nothing.
is (do { my @o; my %h is default(5); sub f($p) { with %h{$p} -> $r { @o.push: $r } }; f("a"); f("a"); @o.push: %h.elems; @o.join("|") }).raku,
    Q｢"5|5|0"｣;
is (do { my @o; my %h; sub f($p) { given %h{$p} -> $r { @o.push: $r.gist } }; f("a"); f("a"); @o.push: %h.elems; @o.join("|") }).raku,
    Q｢"(Any)|(Any)|0"｣;
is (do { my @o; my @h; sub f($p) { given @h[$p] -> $r { @o.push: $r.gist } }; f(2); f(2); @o.push: @h.elems; @o.join("|") }).raku,
    Q｢"(Any)|(Any)|0"｣;
is (do { my @o; my %h; sub f($p) { @o.push: do given %h{$p}<b> -> $r { $r // 4 } }; f("a"); f("a"); @o.push: %h.elems; @o.join("|") }).raku,
    Q｢"4|4|0"｣;
is (do { my @o; my %h; for ^3 { given %h<a> -> $r { @o.push: $r.gist; %h<a> = 1 + ($r // 0); @o.push: $r.gist } }; @o.join("|") }).raku,
    Q｢"(Any)|(Any)|1|1|2|2"｣;
