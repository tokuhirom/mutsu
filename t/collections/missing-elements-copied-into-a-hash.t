use Test;

plan 74;

# An element that does not exist is copied into a hash, an array or an attribute as its value.

is do { CONTROL { when CX::Warn { .resume } }; my %h; my %g = <a b> Z=> (do for <x y> { %h{$_} }); %g<a>++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my %g = <a b> Z=> (do for <x y> { %h{$_} }); %g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my %g = <a b> Z=> (%h<x>, %h<y>); %g<a>++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my %g = <a b> Z=> (%h<x>, %h<y>); %g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my %g = <a b> Z=> <x y>.map({ %h{$_} }); %g<a>++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my %g = <a b> Z=> <x y>.map({ %h{$_} }); %g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my %g; %g{.key} = .value for <a b> Z=> (do for <x y> { %h{$_} }); %g<a>++; join("", (%h.raku, %g,).map(*.gist)) }, '{}{a => 1, b => (Any)}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my %g; %g{.key} = .value for <a b> Z=> (do for <x y> { %h{$_} }); %g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my %g; %g{.key} = .value for <a b> Z=> (%h<x>, %h<y>); %g<a>++; join("", (%h.raku, %g,).map(*.gist)) }, '{}{a => 1, b => (Any)}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my %g; %g{.key} = .value for <a b> Z=> (%h<x>, %h<y>); %g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my @g; @g[0] = .value for <a b> Z=> (%h<x>, %h<y>); @g[0]++; join("", (%h.raku, @g,).map(*.gist)) }, '{}[1]',
    'CONTROL { when CX::Warn { .resume } }; my %h; my @g; @g[0] = .value for <a b> Z=> (%h<x>, %h<y>); @g[0]++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my $g; $g = .value for <a b> Z=> (%h<x>, %h<y>); $g++; join("", (%h.raku, $g,).map(*.gist)) }, '{}1',
    'CONTROL { when CX::Warn { .resume } }; my %h; my $g; $g = .value for <a b> Z=> (%h<x>, %h<y>); $g++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; sub f(*%a) { %a<a>++; %a }; f(|%(<a b> Z=> (do for <x y> { %h{$_} }))); (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; sub f(*%a) { %a<a>++; %a }; f(|%(<a b> Z=> (do for <x y> { %h{$_} })))';
is do { CONTROL { when CX::Warn { .resume } }; my %h; sub f(*%a) { %a<a>++; %a }; f(|%(<a b> Z=> (%h<x>, %h<y>))); (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; sub f(*%a) { %a<a>++; %a }; f(|%(<a b> Z=> (%h<x>, %h<y>)))';
is do { CONTROL { when CX::Warn { .resume } }; my %h; sub f(*%a) { %a<a>++; %a }; f(a => %h<x>); (%h.raku).gist }, '{:x(1)}',
    'CONTROL { when CX::Warn { .resume } }; my %h; sub f(*%a) { %a<a>++; %a }; f(a => %h<x>)';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my %g = a => %h<x>; %g<a>++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my %g = a => %h<x>; %g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my %g = (a => %h<x>, b => %h<y>); %g<a>++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my %g = (a => %h<x>, b => %h<y>); %g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my %g = |(a => %h<x>), b => 1; %g<a>++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my %g = |(a => %h<x>), b => 1; %g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my $g = { a => %h<x> }; $g<a>++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my $g = { a => %h<x> }; $g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my $g = %(a => %h<x>); $g<a>++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my $g = %(a => %h<x>); $g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my %g; %g.push: (a => %h<x>); %g<a>++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my %g; %g.push: (a => %h<x>); %g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my %g; %g.append: 'a', %h<x>; join("", (%h.raku, %g,).map(*.gist)) }, '{}{a => (Any)}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my %g; %g.append: "a", %h<x>';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my %g = 'a', %h<x>; %g<a>++; join("", (%h.raku, %g,).map(*.gist)) }, '{}{a => 1}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my %g = "a", %h<x>; %g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x=>1; my %g = (do for <x y> { %h{$_} }); (%g.raku).gist }, '{"1" => Any}',
    'CONTROL { when CX::Warn { .resume } }; my %h = x=>1; my %g = (do for <x y> { %h{$_} })';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my %g is Map = <a b> Z=> (do for <x y> { %h{$_} }); join("", (%g.raku, %h,).map(*.gist)) }, 'Map.new((:a(Any),:b(Any))){}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my %g is Map = <a b> Z=> (do for <x y> { %h{$_} })';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my $g = (<a b> Z=> (do for <x y> { %h{$_} })).Hash; $g<a>++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my $g = (<a b> Z=> (do for <x y> { %h{$_} })).Hash; $g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my $g = (<a b> Z=> (do for <x y> { %h{$_} })).Map; join("", ($g.raku, %h.raku,).map(*.gist)) }, '$(Map.new((:a(Any),:b(Any)))){}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my $g = (<a b> Z=> (do for <x y> { %h{$_} })).Map';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my %g := (<a b> Z=> (do for <x y> { %h{$_} })).Hash; %g<a>++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my %g := (<a b> Z=> (do for <x y> { %h{$_} })).Hash; %g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my @r = 1, (do for <x y> { %h{$_} })>>.defined; (@r.raku).gist }, '[1, (Bool::False, Bool::False)]',
    'CONTROL { when CX::Warn { .resume } }; my %h; my @r = 1, (do for <x y> { %h{$_} })>>.defined';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my @r = 1, (%h<x>, %h<y>)>>.defined; (@r.raku).gist }, '[1, (Bool::False, Bool::False)]',
    'CONTROL { when CX::Warn { .resume } }; my %h; my @r = 1, (%h<x>, %h<y>)>>.defined';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my @r = 1, <x y>.map({ %h{$_} })>>.defined; (@r.raku).gist }, '[1, (Bool::False, Bool::False)]',
    'CONTROL { when CX::Warn { .resume } }; my %h; my @r = 1, <x y>.map({ %h{$_} })>>.defined';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my $r = (do for <x y> { %h{$_} })>>.defined; ($r.raku).gist }, '$(Bool::False, Bool::False)',
    'CONTROL { when CX::Warn { .resume } }; my %h; my $r = (do for <x y> { %h{$_} })>>.defined';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my @r = 1, (do for <x y> { %h{$_} })>>.raku; (@r.raku).gist }, '[1, ("Any", "Any")]',
    'CONTROL { when CX::Warn { .resume } }; my %h; my @r = 1, (do for <x y> { %h{$_} })>>.raku';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my @r = 1, (do for <x y> { %h{$_} })>>.^name; (@r.raku).gist }, '[1, "List"]',
    'CONTROL { when CX::Warn { .resume } }; my %h; my @r = 1, (do for <x y> { %h{$_} })>>.^name';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my @r = 1, (do for <x y> { %h{$_} })>>.so; (@r.raku).gist }, '[1, (Bool::False, Bool::False)]',
    'CONTROL { when CX::Warn { .resume } }; my %h; my @r = 1, (do for <x y> { %h{$_} })>>.so';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my @r = 1, (do for <x y> { %h{$_} })>>.Bool; (@r.raku).gist }, '[1, (Bool::False, Bool::False)]',
    'CONTROL { when CX::Warn { .resume } }; my %h; my @r = 1, (do for <x y> { %h{$_} })>>.Bool';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my @r = 1, (do for <x y> { %h{$_} })>>.WHAT; (@r.raku).gist }, '[1, (Any, Any)]',
    'CONTROL { when CX::Warn { .resume } }; my %h; my @r = 1, (do for <x y> { %h{$_} })>>.WHAT';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my @r = 1, (do for <x y> { %h{$_} })>>.gist; (@r.raku).gist }, '[1, ("(Any)", "(Any)")]',
    'CONTROL { when CX::Warn { .resume } }; my %h; my @r = 1, (do for <x y> { %h{$_} })>>.gist';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my @r = 1, (do for <x y> { %h{$_} })>>.DEFINITE; (@r.raku).gist }, '[1, (Bool::False, Bool::False)]',
    'CONTROL { when CX::Warn { .resume } }; my %h; my @r = 1, (do for <x y> { %h{$_} })>>.DEFINITE';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my @r = 1, (do for <x y> { %h{$_} })>>.item; (@r.raku).gist }, '[1, (Any, Any)]',
    'CONTROL { when CX::Warn { .resume } }; my %h; my @r = 1, (do for <x y> { %h{$_} })>>.item';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my @r = 1, (do for <x y> { %h{$_} })>>.elems; (@r.raku).gist }, '[1, (1, 1)]',
    'CONTROL { when CX::Warn { .resume } }; my %h; my @r = 1, (do for <x y> { %h{$_} })>>.elems';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my class C { has %.m }; my $o = C.new(m => (<a b> Z=> (do for <x y> { %h{$_} }))); $o.m<a>++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my class C { has %.m }; my $o = C.new(m => (<a b> Z=> (do for <x y> { %h{$_} }))); $o.m<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my %g{Any} = <a b> Z=> (do for <x y> { %h{$_} }); %g<a>++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my %g{Any} = <a b> Z=> (do for <x y> { %h{$_} }); %g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my Any %g = <a b> Z=> (do for <x y> { %h{$_} }); %g<a>++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my Any %g = <a b> Z=> (do for <x y> { %h{$_} }); %g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my %g = 1 => 2, |(<a b> Z=> (do for <x y> { %h{$_} })); %g<a>++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my %g = 1 => 2, |(<a b> Z=> (do for <x y> { %h{$_} })); %g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my %g = classify { $_.defined }, (do for <x y> { %h{$_} }); (%g.raku).gist }, '{:False($[Any, Any])}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my %g = classify { $_.defined }, (do for <x y> { %h{$_} })';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my $s = set(do for <x y> { %h{$_} }); ($s.raku).gist }, 'Set.new(Any)',
    'CONTROL { when CX::Warn { .resume } }; my %h; my $s = set(do for <x y> { %h{$_} })';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my $p = (a => %h<x>); my @g; @g[0] = $p.value; @g[0]++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my $p = (a => %h<x>); my @g; @g[0] = $p.value; @g[0]++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my $p = (<a b> Z=> (%h<x>, %h<y>))[0]; my @g; @g[0] = $p.value; @g[0]++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my $p = (<a b> Z=> (%h<x>, %h<y>))[0]; my @g; @g[0] = $p.value; @g[0]++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my $p = (<a b> Z=> (%h<x>, %h<y>))[0]; my $v = $p.value; $v++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my $p = (<a b> Z=> (%h<x>, %h<y>))[0]; my $v = $p.value; $v++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my $p = (<a b> Z=> (%h<x>, %h<y>))[0]; join("", ($p.value.defined, $p.value.raku, $p.raku,).map(*.gist)) }, 'FalseAny:a(Any)',
    'CONTROL { when CX::Warn { .resume } }; my %h; my $p = (<a b> Z=> (%h<x>, %h<y>))[0]';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my $p = (<a b> Z=> (%h<x>, %h<y>))[0]; $p.value = 4; (%h.raku).gist }, '{:x(4)}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my $p = (<a b> Z=> (%h<x>, %h<y>))[0]; $p.value = 4';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my @l = (%h<x>, %h<y>); my %g; %g<a> = @l[0]; %g<a>++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my @l = (%h<x>, %h<y>); my %g; %g<a> = @l[0]; %g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my $l = (%h<x>, %h<y>); my %g; %g<a> = $l[0]; %g<a>++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my $l = (%h<x>, %h<y>); my %g; %g<a> = $l[0]; %g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my $l = (%h<x>, %h<y>); my %g; for $l.list { %g<a> = $_ }; %g<a>++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my $l = (%h<x>, %h<y>); my %g; for $l.list { %g<a> = $_ }; %g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my $l = (%h<x>, %h<y>); my %g; for $l.list -> $v { %g<a> = $v }; %g<a>++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my $l = (%h<x>, %h<y>); my %g; for $l.list -> $v { %g<a> = $v }; %g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my $l = (%h<x>, %h<y>); my %g; %g<a b> = $l.list; %g<a>++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my $l = (%h<x>, %h<y>); my %g; %g<a b> = $l.list; %g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my $l = (%h<x>, %h<y>); my %g; (%g<a>, %g<b>) = $l.list; %g<a>++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my $l = (%h<x>, %h<y>); my %g; (%g<a>, %g<b>) = $l.list; %g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my $l = (%h<x>, %h<y>); my ($a, $b) = $l.list; $a++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my $l = (%h<x>, %h<y>); my ($a, $b) = $l.list; $a++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my $l = (%h<x>, %h<y>); my %g; %g<a> = $l.first(!*.defined); %g<a>++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my $l = (%h<x>, %h<y>); my %g; %g<a> = $l.first(!*.defined); %g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my $l = (%h<x>, %h<y>); my %g; %g<a> = $l.head; %g<a>++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my $l = (%h<x>, %h<y>); my %g; %g<a> = $l.head; %g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my $l = (%h<x>, %h<y>); my %g; %g<a> //= $l.head; %g<a>++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my $l = (%h<x>, %h<y>); my %g; %g<a> //= $l.head; %g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my $l = (%h<x>, %h<y>); my $c = class { has $.x is rw }.new; $c.x = $l.head; $c.x++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my $l = (%h<x>, %h<y>); my $c = class { has $.x is rw }.new; $c.x = $l.head; $c.x++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my $l = (%h<x>, %h<y>); my $c = class { has $.x is rw }.new(x => $l.head); $c.x++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my $l = (%h<x>, %h<y>); my $c = class { has $.x is rw }.new(x => $l.head); $c.x++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my @g; @g[0;1] = $_ for (%h<x>, %h<y>); @g[0;1]++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my @g; @g[0;1] = $_ for (%h<x>, %h<y>); @g[0;1]++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my @g; @g[0][1] = $_ for (%h<x>, %h<y>); @g[0][1]++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my @g; @g[0][1] = $_ for (%h<x>, %h<y>); @g[0][1]++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my $v; $v = $_ for (%h<x>, %h<y>); $v++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my $v; $v = $_ for (%h<x>, %h<y>); $v++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my @g; @g[0] = .value for (a => %h<x>, b => %h<y>); @g[0]++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my @g; @g[0] = .value for (a => %h<x>, b => %h<y>); @g[0]++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my @g; @g.push(.value) for <a b> Z=> (%h<x>, %h<y>); @g[0]++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my @g; @g.push(.value) for <a b> Z=> (%h<x>, %h<y>); @g[0]++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my @g; @g.push: .key, .value for <a b> Z=> (%h<x>, %h<y>); @g[1]++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my @g; @g.push: .key, .value for <a b> Z=> (%h<x>, %h<y>); @g[1]++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my @g = (<a b> Z=> (%h<x>, %h<y>)).map(*.value); @g[0]++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my @g = (<a b> Z=> (%h<x>, %h<y>)).map(*.value); @g[0]++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my @g = (<a b> Z=> (%h<x>, %h<y>))>>.value; @g[0]++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my @g = (<a b> Z=> (%h<x>, %h<y>))>>.value; @g[0]++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my @g = (<a b> Z (%h<x>, %h<y>)).map({ .[1] }); @g[0]++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my @g = (<a b> Z (%h<x>, %h<y>)).map({ .[1] }); @g[0]++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my @g = (<a b> Z (%h<x>, %h<y>)).flat; @g[1]++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my @g = (<a b> Z (%h<x>, %h<y>)).flat; @g[1]++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my @g; for <a b> Z (%h<x>, %h<y>) -> ($k, $v) { @g[0] = $v }; @g[0]++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my @g; for <a b> Z (%h<x>, %h<y>) -> ($k, $v) { @g[0] = $v }; @g[0]++';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my %g; for <a b> Z (%h<x>, %h<y>) -> ($k, $v) { %g{$k} = $v }; %g<a>++; (%h.raku).gist }, '{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my %g; for <a b> Z (%h<x>, %h<y>) -> ($k, $v) { %g{$k} = $v }; %g<a>++';
is do { CONTROL { when CX::Warn { .resume } }; my @a; my $l = (@a[1], @a[2]); my @g; @g[0] = $l[0]; @g[0]++; (@a.raku).gist }, '[]',
    'CONTROL { when CX::Warn { .resume } }; my @a; my $l = (@a[1], @a[2]); my @g; @g[0] = $l[0]; @g[0]++';
is do { CONTROL { when CX::Warn { .resume } }; my @a; my @g; @g[0] = .value for <a b> Z=> (@a[1], @a[2]); @g[0]++; (@a.raku).gist }, '[]',
    'CONTROL { when CX::Warn { .resume } }; my @a; my @g; @g[0] = .value for <a b> Z=> (@a[1], @a[2]); @g[0]++';
is do { CONTROL { when CX::Warn { .resume } }; my @a; my %g = <a b> Z=> (@a[1], @a[2]); %g<a>++; (@a.raku).gist }, '[]',
    'CONTROL { when CX::Warn { .resume } }; my @a; my %g = <a b> Z=> (@a[1], @a[2]); %g<a>++';
