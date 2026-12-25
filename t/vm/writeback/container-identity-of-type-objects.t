use Test;

# `=:=` of variables and parameters that hold the same type object.
# https://github.com/tokuhirom/mutsu/issues/24114
plan 9;

is (do { my @o; sub g($p, $q) { $p =:= $q }; @o.push: (g(Exception,Exception), g(5,5), g("a","a")).gist; my $x = Exception; @o.push: (g($x,$x)).gist; my $o = Exception.new; @o.push: (g($o,$o), g(&say,&say)).gist;; @o.join("|") }).raku,
    Q｢"(False False False)|False|(False False)"｣;
is (do { my @o; sub g(Exception $p, Exception $q) { $p =:= $q }; @o.push: (g(Exception,Exception)).gist; my $x = Exception; @o.push: (g($x,$x)).gist; my $o = Exception.new; @o.push: (g($o,$o)).gist;; @o.join("|") }).raku,
    Q｢"True|True|True"｣;
is (do { my @o; sub g($p, \q) { $p =:= q }; @o.push: (g(Exception,Exception), g(5,5)).gist; my $x = Exception; @o.push: (g($x,$x)).gist; my $o = Exception.new; @o.push: (g($o,$o)).gist;; @o.join("|") }).raku,
    Q｢"(False False)|False|False"｣;
is (do { my @o; sub g(\p, \q) { p =:= q }; @o.push: (g(Exception,Exception), g(5,5)).gist; my $x = Exception; @o.push: (g($x,$x)).gist; my $y = Exception; @o.push: (g($x,$y), g($x,Exception)).gist;; @o.join("|") }).raku,
    Q｢"(True True)|True|(False False)"｣;
is (do { my @o; my $x = Exception; my $y := $x; my $z := Exception; my $w := Exception; @o.push: ($x =:= $y, $z =:= $w, $z =:= $x, $y =:= Exception, $z =:= Exception).gist;; @o.join("|") }).raku,
    Q｢"(True True False False True)"｣;
is (do { my @o; sub g($p) { $p =:= Exception }; @o.push: (g(Exception)).gist; my $x = Exception; @o.push: (g($x)).gist;; @o.join("|") }).raku,
    Q｢"False|False"｣;
is (do { my @o; sub g($p is rw, $q is rw) { $p =:= $q }; my $x = Exception; my $y = Exception; @o.push: (g($x,$y), g($x,$x)).gist;; @o.join("|") }).raku,
    Q｢"(False True)"｣;
is (do { my @o; sub g($p is raw, $q is raw) { $p =:= $q }; my $x = Exception; my $y = Exception; @o.push: (g($x,$y), g($x,$x), g(Exception,Exception)).gist;; @o.join("|") }).raku,
    Q｢"(False True True)"｣;
is (do { my @o; my $b = -> $p, $q { $p =:= $q }; @o.push: ($b(Exception,Exception)).gist; for Exception,Exception -> $p, $q { @o.push: ($p =:= $q).gist; }; @o.join("|") }).raku,
    Q｢"False|False"｣;
