use Test;

# The invocant a method literal declares: its name, traits and type.
# https://github.com/tokuhirom/mutsu/issues/24081
plan 10;

is (do { my @o; my $m = method ($s: $x) { self.raku ~ $s.raku ~ $x }; @o.push: (5.$m(3)).gist; @o.push: ($m.signature.raku, $m.arity, $m.count).gist;; @o.join("|") }).raku,
    Q｢"553|(:(\$s:: \$x, *\%_) 2 2)"｣;
is (do { my @o; my $m = method (\SELF: $x) { self.raku ~ SELF.raku ~ $x }; @o.push: (5.$m(3)).gist; @o.push: ($m.signature.raku, $m.arity).gist;; @o.join("|") }).raku,
    Q｢"553|(:(\\SELF:: \$x, *\%_) 2)"｣;
is (do { my @o; my $m = method (Int $s:) { $s }; try { "a".$m }; @o.push: ($!.message).gist; @o.push: ($m.signature.raku).gist;; @o.join("|") }).raku,
    Q｢"Type check failed in binding to parameter '\$s'; expected Int but got Str (\"a\")|:(Int \$s:: *\%_)"｣;
is (do { my @o; my $m = method (Int:D $s: Int $y) { $s + $y }; @o.push: (5.$m(3)).gist; try { Int.$m(3) }; @o.push: ($!.^name).gist; @o.push: ($m.signature.params[0].invocant).gist;; @o.join("|") }).raku,
    Q｢"8|X::Parameter::InvalidConcreteness|True"｣;
is (do { my @o; my $m = method ($s is copy:) { $s = 4; $s }; my $n = 1; @o.push: ($n.$m, $n).gist;; @o.join("|") }).raku,
    Q｢"(4 1)"｣;
is (do { my @o; class A7 { has $.q = 2; method g { my $m = method ($s: $k) { $!q + $k + $s.q }; self.$m(5) } }; @o.push: (A7.new.g).gist;; @o.join("|") }).raku,
    Q｢"9"｣;
is (do { my @o; class A8 { has $.q = 2 }; A8.^add_method("zz", method ($s: $k) { $s.q + self.q + $k }); A8.^compose; @o.push: (A8.new.zz(4)).gist;; @o.join("|") }).raku,
    Q｢"8"｣;
is (do { my @o; my $m = method (::T $s:) { T.^name }; @o.push: (5.$m).gist;; @o.join("|") }).raku,
    Q｢"Int"｣;
is (do { my @o; my $m = my method foo(\SELF: $x) { SELF = $x }; my $n = 1; $n.$m(8); @o.push: ($n).gist; $m($n, 9); @o.push: ($n).gist;; @o.join("|") }).raku,
    Q｢"8|9"｣;
is (do { my @o; my $m = method ($s where * > 3:) { $s }; try { 1.$m }; @o.push: ($!.defined).gist; @o.push: (5.$m).gist;; @o.join("|") }).raku,
    Q｢"True|5"｣;
