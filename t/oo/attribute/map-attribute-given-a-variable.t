use Test;

plan 29;

# A `Map` attribute stores what it is given as `my %m is Map = ...` does: a list or
# a set in a variable gives its entries

is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => $c).m; ($m).gist }, 'Map.new((j => 2, k => 1))',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => $c).m';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); (Map($c)).gist }, 'Map.new((j => 2, k => 1))',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1)';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => $l).m; ($m).gist }, 'Map.new((k => 1))',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => $l).m';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); (Map($l)).gist }, 'Map.new((k => 1))',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1)';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => $(@p[0, 1])).m; ($m).gist }, 'Map.new((k => 1))',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => $(@p[0, 1])).m';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); join("", (Map($(@p[0, 1])),).map(*.gist)) }, 'Map.new((k => 1))',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1)';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => @p.rotor(2)).m; ($m).gist }, 'Map.new((k 1 => (j 2)))',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => @p.rotor(2)).m';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => set("a")).m; ($m).gist }, 'Map.new((a => True))',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => set("a")).m';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); (Map(set("a"))).gist }, 'Map.new((a => True))',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1)';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class MM is Map { }; my class A { has %.m is MM }; my $m = A.new(m => set("a")).m; ($m).gist }, 'MM.new((a => True))',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class MM is Map { }; my class A { has %.m is MM }; my $m = A.new(m => set("a")).m';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => bag("a","a")).m; ($m).gist }, 'Map.new((a => 2))',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => bag("a","a")).m';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); (Map(bag("a","a"))).gist }, 'Map.new((a => 2))',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1)';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class MM is Map { }; my class A { has %.m is MM }; my $m = A.new(m => bag("a","a")).m; ($m).gist }, 'MM.new((a => 2))',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class MM is Map { }; my class A { has %.m is MM }; my $m = A.new(m => bag("a","a")).m';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => SetHash.new("a")).m; ($m).gist }, 'Map.new((a => True))',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => SetHash.new("a")).m';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); (Map(SetHash.new("a"))).gist }, 'Map.new((a => True))',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1)';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class MM is Map { }; my class A { has %.m is MM }; my $m = A.new(m => SetHash.new("a")).m; ($m).gist }, 'MM.new((a => True))',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class MM is Map { }; my class A { has %.m is MM }; my $m = A.new(m => SetHash.new("a")).m';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => (k => $v)).m; ($m).gist }, 'Map.new((k => 3))',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => (k => $v)).m';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); (Map((k => $v))).gist }, 'Map.new((k => 3))',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1)';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => @p[0,1]).m; ($m).gist }, 'Map.new((k => 1))',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => @p[0,1]).m';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); (Map(@p[0,1])).gist }, 'Map.new((k => 1))',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1)';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => ("k", (1,2))).m; ($m).gist }, 'Map.new((k => (1 2)))',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => ("k", (1,2))).m';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => ("k", Nil)).m; ($m).gist }, 'Map.new((k => Nil))',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => ("k", Nil)).m';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => (("k",1),("j",2))).m; ($m).gist }, 'Map.new((k 1 => (j 2)))',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => (("k",1),("j",2))).m';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => ("k", $v)).m; $m<k> = 5; join("", (($m, $v, @p, $c),).map(*.gist)) }, '(Map.new((k => 5)) 5 [k 1 j 2] [k 1 j 2])',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => ("k", $v)).m; $m<k> = 5';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => @p).m; $m<k> = 5; join("", (($m, $v, @p, $c),).map(*.gist)) }, '(Map.new((j => 2, k => 5)) 3 [k 5 j 2] [k 1 j 2])',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => @p).m; $m<k> = 5';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => $c).m; $m<k> = 5; join("", (($m, $v, @p, $c),).map(*.gist)) }, '(Map.new((j => 2, k => 5)) 3 [k 1 j 2] [k 5 j 2])',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => $c).m; $m<k> = 5';
is do { my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => (k => $v)).m; $m<k> = 5; join("", (($m, $v, @p, $c),).map(*.gist)) }, '(Map.new((k => 5)) 5 [k 1 j 2] [k 1 j 2])',
    'my $v = 3; my @p = "k", 1, "j", 2; my $c = ["k", 1, "j", 2]; my $l = ("k", 1); my class A { has %.m is Map }; my $m = A.new(m => (k => $v)).m; $m<k> = 5';
is do { my @p = 1; my $m = Map.new("k", @p[3]); $_ = 6 for $m.values; (@p).gist }, '[1]',
    'my @p = 1; my $m = Map.new("k", @p[3]); $_ = 6 for $m.values';
is do { my %p = a=>1; my $m = Map.new("k", %p<z>); $_ = 6 for $m.values; (%p).gist }, '{a => 1}',
    'my %p = a=>1; my $m = Map.new("k", %p<z>); $_ = 6 for $m.values';
