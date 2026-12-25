use Test;

# A Pair written inside a call argument, at any depth, keeps the container of
# its value just as it does outside a call (#23935).
plan 29;

is (do { my $x=1; sub f($a){ $a }; f(do { my $p=a=>$x; $p.value=5; $x }) }).raku,
    Q｢5｣;
is (do { my $x=1; sub f($a){ $a }; f((if 1 { my $p=a=>$x; $p.value=5; $x })) }).raku,
    Q｢5｣;
is (do { my @o; my $x=1; sub g(@a){ @a[0].value=7 }; g([a=>$x]); @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my $x=1; sub g(@a){ @a[0].value=7 }; g((a=>$x,)); @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my $x=1; sub g($h){ $h<a>=7 }; g({a=>$x}); @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"1"｣;
is (do { my @o; my $x=1; sub g(*@a){ @a[0].value=7 }; g((a=>$x)); @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my $x=1; sub g($p){ $p.value.value=7 }; g((b=>(a=>$x))); @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my $x=1; my @a; @a.push((a=>$x)); $x=2; @o.push: (@a).gist; @o.join("|") }).raku,
    Q｢"[a => 2]"｣;
is (do { my @o; my $x=1; my @a; @a.push([a=>$x]); $x=2; @o.push: (@a).gist; @o.join("|") }).raku,
    Q｢"[[a => 2]]"｣;
is (do { my @o; my $x=1; my @a; @a.push((a=>$x,)); @a[0][0].value=4; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"4"｣;
is (do { my @o; my $x=1; my @a; push @a, (a=>$x); $x=2; @o.push: (@a).gist; @o.join("|") }).raku,
    Q｢"[a => 2]"｣;
is (do { my @o; my $x=1; my $h=Map.new((a=>$x)); $x=2; @o.push: ($h).gist; @o.join("|") }).raku,
    Q｢"Map.new((a => 2))"｣;
is (do { my @o; my $x=1; my $h=hash((a=>$x)); $x=2; @o.push: ($h).gist; @o.join("|") }).raku,
    Q｢"\{a => 1}"｣;
is (do { my @o; my $x=1; my $h=%((a=>$x)); $x=2; @o.push: ($h).gist; @o.join("|") }).raku,
    Q｢"\{a => 1}"｣;
is (do { my @o; my $x=1; class R16 { has %.h; has @.a }; my $o=R16.new(h=>{a=>$x}, a=>[b=>$x]); $x=2; @o.push: ($o.h, $o.a).gist; @o.join("|") }).raku,
    Q｢"(\{a => 1} [b => 2])"｣;
is (do { my @o; my $x=1; my $b=bag((a=>$x)); $x=2; @o.push: ($b).gist; @o.join("|") }).raku,
    Q｢"Bag(a => 2)"｣;
is (do { my @o; my $x=1; my $b=(a=>$x).Bag; $x=2; @o.push: ($b).gist; @o.join("|") }).raku,
    Q｢"Bag(a)"｣;
is (do { my @o; my $x=1; my $s=set((a=>$x)); $x=2; @o.push: ($s).gist; @o.join("|") }).raku,
    Q｢"Set(a => 2)"｣;
is (do { my @o; my $x=1; sub g(%h){ %h<a>=3; }; g({a=>$x}); @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"1"｣;
is (do { my @o; my $x=1; sub g(%h){ @o.push: (%h<a>.VAR.^name).gist; }; g({a=>$x});; @o.join("|") }).raku,
    Q｢"Scalar"｣;
is (do { my @o; my $x=1; my %h; %h.append('k', (a=>$x)); $x=2; @o.push: (%h).gist; @o.join("|") }).raku,
    Q｢"\{k => a => 2}"｣;
is (do { my @o; my $x=1; my @r; for ^3 { $x=$_; @r.push((k=>$x)) }; @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[k => 2 k => 2 k => 2]"｣;
is (do { my @o; my @r; for ^3 { my $x=$_; @r.push((k=>$x)) }; @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[k => 0 k => 1 k => 2]"｣;
is (do { my @o; my @r; for ^3 { @r.push((k=>$_)) }; @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[k => 0 k => 1 k => 2]"｣;
is (do { my @o; my @r; my $i=0; while $i < 3 { @r.push([k => $i]); $i++ }; @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[[k => 3] [k => 3] [k => 3]]"｣;
is (do { my @o; my @r; my $i=0; while $i < 3 { @r.push({k => $i}); $i++ }; @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[\{k => 0} \{k => 1} \{k => 2}]"｣;
is (do { my @o; my $x=1; sub g(:$n){ $n[0].value=8 }; g(n=>[a=>$x]); @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"8"｣;
is (do { my @o; my $x=1; my $j=any((a=>$x)); $x=2; @o.push: ($j.gist).gist; @o.join("|") }).raku,
    Q｢"any(a => 2)"｣;
is (do { my @o; my $x=1; my $c=Pair.new("k",(a=>$x)); $x=2; @o.push: ($c).gist; @o.join("|") }).raku,
    Q｢"k => a => 2"｣;
