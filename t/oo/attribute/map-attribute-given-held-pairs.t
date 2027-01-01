use Test;

plan 9;

# An `is Map` attribute reads the Pairs that variables and elements hold as entries, and the keys of an object hash as text (#26022).

is do { my class A { has %.m is Map }; my @q = (k => 1), (j => 2); (A.new(m => @q[0,1]).m.sort).gist }, '(j => 2 k => 1)',
    'my class A { has %.m is Map }; my @q = (k => 1), (j => 2)';
is do { my class A { has %.m is Map }; my @q = (k => 1), (j => 2); (A.new(m => @q.grep({ True })).m.sort).gist }, '(j => 2 k => 1)',
    'my class A { has %.m is Map }; my @q = (k => 1), (j => 2)';
is do { my class A { has %.m is Map }; my @q = (k => 1), (j => 2); join("", (A.new(m => (@q[0], @q[1])).m.sort,).map(*.gist)) }, '(j => 2 k => 1)',
    'my class A { has %.m is Map }; my @q = (k => 1), (j => 2)';
is do { my class A { has %.m is Map }; my $o = (k => 1); join("", (A.new(m => ($o, (j => 2))).m.sort,).map(*.gist)) }, '(j => 2 k => 1)',
    'my class A { has %.m is Map }; my $o = (k => 1)';
is do { my @q = (k => 1), (j => 2); my $r = @q[0, 1]; (Map($r).sort).gist }, '(j => 2 k => 1)',
    'my @q = (k => 1), (j => 2); my $r = @q[0, 1]';
is do { my class A { has %.m is Map }; my %o{Int} = 1 => 2; (A.new(m => %o).m.raku).gist }, 'Map.new(("1" => 2))',
    'my class A { has %.m is Map }; my %o{Int} = 1 => 2';
is do { my class A { has %.m is Map }; my %o{Int} = 1 => 2; (A.new(m => %o).m<1>).gist }, '2',
    'my class A { has %.m is Map }; my %o{Int} = 1 => 2';
is do { my class A { has %.m is Map }; my %o{Any} = a => 2; (A.new(m => %o).m.raku).gist }, 'Map.new((:a(2)))',
    'my class A { has %.m is Map }; my %o{Any} = a => 2';
is do { my class A { has %.m is Map }; my %o{Int} = 1 => 2; my $a = A.new(m => %o); $a.m<1> = 5; ($a.m.raku).gist }, 'Map.new(("1" => 5))',
    'my class A { has %.m is Map }; my %o{Int} = 1 => 2; my $a = A.new(m => %o); $a.m<1> = 5';
