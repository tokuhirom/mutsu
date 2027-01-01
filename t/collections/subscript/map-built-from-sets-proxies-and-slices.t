use Test;

plan 21;

# What a Map takes from a QuantHash, a Proxy, a slice and an attribute (#25998).

is do { my $e = (try { Map.new(set("a")); 1 }) // $!.^name; ($e).gist }, 'X::Hash::Store::OddNumber',
    'my $e = (try { Map.new(set("a")); 1 }) // $!.^name';
is do { my $e = (try { Map.new(bag("a", "a")); 1 }) // $!.^name; ($e).gist }, 'X::Hash::Store::OddNumber',
    'my $e = (try { Map.new(bag("a", "a")); 1 }) // $!.^name';
is do { my $e = (try { Hash.new(<a b>.Set); 1 }) // $!.^name; ($e).gist }, 'X::Hash::Store::OddNumber',
    'my $e = (try { Hash.new(<a b>.Set); 1 }) // $!.^name';
is do { my $m = Map.new("k", set("a")); ($m<k>.^name).gist }, 'Set',
    'my $m = Map.new("k", set("a"))';
is do { my $h = Hash.new(SetHash.new("a"), 1); ($h.values).gist }, '(1)',
    'my $h = Hash.new(SetHash.new("a"), 1)';
is do { my $s = 0; my $p := Proxy.new(FETCH => { 3 }, STORE => -> $, $v { $s = $v }); my $q = Map.new("k", $p); $q<k> = 4; join("", (($s, $q<k>),).map(*.gist)) }, '(0 4)',
    'my $s = 0; my $p := Proxy.new(FETCH => { 3 }, STORE => -> $, $v { $s = $v }); my $q = Map.new("k", $p); $q<k> = 4';
is do { my $s = 0; my $p := Proxy.new(FETCH => { 3 }, STORE => -> $, $v { $s = $v }); my $q = Hash.new("k", $p); $q<k> = 4; join("", (($s, $q<k>),).map(*.gist)) }, '(0 4)',
    'my $s = 0; my $p := Proxy.new(FETCH => { 3 }, STORE => -> $, $v { $s = $v }); my $q = Hash.new("k", $p); $q<k> = 4';
is do { my $p := Proxy.new(FETCH => { 3 }, STORE => -> $, $v { }); my $m = Map.new((k => $p)); ($m<k>.VAR.^name).gist }, 'Proxy',
    'my $p := Proxy.new(FETCH => { 3 }, STORE => -> $, $v { }); my $m = Map.new((k => $p))';
is do { my class A { has %.m is Map }; (A.new(m => {k => 1}).m.raku).gist }, 'Map.new((:k(1)))',
    'my class A { has %.m is Map }';
is do { my class A { has %.m is Map }; join("", (A.new(m => Map.new("k", 1)).m.raku,).map(*.gist)) }, 'Map.new((:k(1)))',
    'my class A { has %.m is Map }';
is do { my class A { has %.m is Map }; (A.new(m => (k => 1)).m.raku).gist }, 'Map.new((:k(1)))',
    'my class A { has %.m is Map }';
is do { my class A { has %.m is Map }; join("", (A.new(m => ("k", 1)).m.raku,).map(*.gist)) }, 'Map.new((:k(1)))',
    'my class A { has %.m is Map }';
is do { my class A { has %.m is Map }; (A.new.m.^name).gist }, 'Map',
    'my class A { has %.m is Map }';
is do { my class A { has %.m is Map }; my $e = (try { A.new(m => {k => 1}).m<z> = 2; 1 }) // "refused"; ($e).gist }, 'refused',
    'my class A { has %.m is Map }; my $e = (try { A.new(m => {k => 1}).m<z> = 2; 1 }) // "refused"';
is do { my @p = "k", 1; my %m is Map = @p[0, 1]; %m<k> = 5; join("", ((@p, %m<k>),).map(*.gist)) }, '([k 5] 5)',
    'my @p = "k", 1; my %m is Map = @p[0, 1]; %m<k> = 5';
is do { my @p = "k", 1; my %m is Map = @p.list; %m<k> = 5; join("", ((@p, %m<k>),).map(*.gist)) }, '([k 5] 5)',
    'my @p = "k", 1; my %m is Map = @p.list; %m<k> = 5';
is do { my @p = "k", 1; my %m is Map = @p.map({ $_ }); %m<k> = 5; join("", ((@p, %m<k>),).map(*.gist)) }, '([k 5] 5)',
    'my @p = "k", 1; my %m is Map = @p.map({ $_ }); %m<k> = 5';
is do { my @p = "k", 1; my %m is Map = @p.reverse.reverse; %m<k> = 5; join("", ((@p, %m<k>),).map(*.gist)) }, '([k 5] 5)',
    'my @p = "k", 1; my %m is Map = @p.reverse.reverse; %m<k> = 5';
is do { my @p = "k", 1; my %m is Map = @p[*]; %m<k> = 5; join("", ((@p, %m<k>),).map(*.gist)) }, '([k 5] 5)',
    'my @p = "k", 1; my %m is Map = @p[*]; %m<k> = 5';
is do { my @p = "k", 1, "j", 2; my %m is Map = @p[2, 3]; (%m.raku).gist }, 'Map.new((:j(2)))',
    'my @p = "k", 1, "j", 2; my %m is Map = @p[2, 3]';
is do { my %h = k => 1; my %m is Map = %h.pairs; %m<k> = 5; join("", ((%h, %m<k>),).map(*.gist)) }, '({k => 5} 5)',
    'my %h = k => 1; my %m is Map = %h.pairs; %m<k> = 5';
