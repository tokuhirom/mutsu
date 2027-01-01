use Test;

plan 33;

# The hash that a slice store puts into an undefined `$` variable is one item.

is do { my $r; $r<a b> = 1, 2; ($r.raku).gist }, '${:a(1), :b(2)}',
    'my $r; $r<a b> = 1, 2';
is do { my $r = Any; $r<a b> = 1, 2; ($r.raku).gist }, '${:a(1), :b(2)}',
    'my $r = Any; $r<a b> = 1, 2';
is do { my $r = Any; $r<a> = 1; ($r.raku).gist }, '${:a(1)}',
    'my $r = Any; $r<a> = 1';
is do { my $r = Any; $r[0,1] = 1, 2; ($r.raku).gist }, '$[1, 2]',
    'my $r = Any; $r[0,1] = 1, 2';
is do { my $r = Any; $r[^2] = 1, 2; ($r.raku).gist }, '$[1, 2]',
    'my $r = Any; $r[^2] = 1, 2';
is do { my $r = Any; $r{"a","b"} = 1, 2; ($r.raku).gist }, '${:a(1), :b(2)}',
    'my $r = Any; $r{"a","b"} = 1, 2';
is do { my $r = Any; $r<a b>:delete; ($r.raku).gist }, 'Any',
    'my $r = Any; $r<a b>:delete';
is do { my $r = Any; ($r<a>, $r<b>) = 1, 2; ($r.raku).gist }, '${:a(1), :b(2)}',
    'my $r = Any; ($r<a>, $r<b>) = 1, 2';
is do { my $r = Any; $r<a b> »=» (1, 2); ($r.raku).gist }, '${:a(1), :b(2)}',
    'my $r = Any; $r<a b> »=» (1, 2)';
is do { my class O { }; my $r = O; $r[0] = 1; ($r.raku).gist }, '$[1]',
    'my class O { }; my $r = O; $r[0] = 1';
is do { my class O { }; my $r = O; $r<a> = 1; ($r.raku).gist }, '${:a(1)}',
    'my class O { }; my $r = O; $r<a> = 1';
is do { my class O { }; my $r = O; $r<a b> = 1, 2; ($r.raku).gist }, '${:a(1), :b(2)}',
    'my class O { }; my $r = O; $r<a b> = 1, 2';
is do { my class C { has $.r is rw; method m { $!r<a b> = 1, 2; $!r.raku } }; (C.new.m).gist }, '${:a(1), :b(2)}',
    'my class C { has $.r is rw; method m { $!r<a b> = 1, 2; $!r.raku } }';
is do { my class C { has $.r is rw }; my $o = C.new; $o.r<a b> = 1, 2; ($o.r.raku).gist }, '${:a(1), :b(2)}',
    'my class C { has $.r is rw }; my $o = C.new; $o.r<a b> = 1, 2';
is do { my %h; %h<x><a b> = 1, 2; (%h.raku).gist }, '{:x(${:a(1), :b(2)})}',
    'my %h; %h<x><a b> = 1, 2';
is do { my @h; @h[0]<a b> = 1, 2; (@h.raku).gist }, '[{:a(1), :b(2)},]',
    'my @h; @h[0]<a b> = 1, 2';
is do { my %h; %h<x>[0,1] = 1, 2; (%h.raku).gist }, '{:x($[1, 2])}',
    'my %h; %h<x>[0,1] = 1, 2';
is do { our $r; $r<a b> = 1, 2; ($r.raku).gist }, '${:a(1), :b(2)}',
    'our $r; $r<a b> = 1, 2';
is do { my $r; sub f { $r<a b> = 1, 2 }; f; ($r.raku).gist }, '${:a(1), :b(2)}',
    'my $r; sub f { $r<a b> = 1, 2 }; f';
is do { sub f($r is rw) { $r<a b> = 1, 2 }; my $r; f($r); ($r.raku).gist }, '${:a(1), :b(2)}',
    'sub f($r is rw) { $r<a b> = 1, 2 }; my $r; f($r)';
is do { my $r; given $r { $_<a b> = 1, 2 }; ($r.raku).gist }, '${:a(1), :b(2)}',
    'my $r; given $r { $_<a b> = 1, 2 }';
is do { my \r = my $; r<a b> = 1, 2; (r.raku).gist }, '${:a(1), :b(2)}',
    'my r = my $; r<a b> = 1, 2';
is do { my $*d; $*d<a b> = 1, 2; ($*d.raku).gist }, '${:a(1), :b(2)}',
    'my $*d; $*d<a b> = 1, 2';
is do { my $r = Any; $r{0..1} = 1, 2; ($r.raku).gist }, '${"0" => 1, "1" => 2}',
    'my $r = Any; $r{0..1} = 1, 2';
is do { my $r = Any; $r[0]<a b> = 1, 2; ($r.raku).gist }, '$[{:a(1), :b(2)},]',
    'my $r = Any; $r[0]<a b> = 1, 2';
is do { my $r = Any; $r{1;2} = 3; ($r.raku).gist }, '${"1" => ${"2" => 3}}',
    'my $r = Any; $r{1;2} = 3';
is do { my $r = Any; $r<a b> := 1, 2; ($r.raku).gist }, '${:a(1), :b(2)}',
    'my $r = Any; $r<a b> := 1, 2';
is do { my $r = Any; $r<a b>.sink; ($r.raku).gist }, 'Any',
    'my $r = Any; $r<a b>.sink';
is do { my Hash $r; $r<a b> = 1, 2; ($r.raku).gist }, '${:a(1), :b(2)}',
    'my Hash $r; $r<a b> = 1, 2';
is do { my Array $r; $r[0,1] = 1, 2; ($r.raku).gist }, '$[1, 2]',
    'my Array $r; $r[0,1] = 1, 2';
is do { my Array $r; $r[^2] = 1, 2; ($r.raku).gist }, '$[1, 2]',
    'my Array $r; $r[^2] = 1, 2';
is do { my Cool $r; try $r<a b> = 1, 2; ($r.raku).gist }, '${:a(1), :b(2)}',
    'my Cool $r; try $r<a b> = 1, 2';
is do { my $r is default(5); try $r<a b> = 1, 2; ($r.raku).gist }, '5',
    'my $r is default(5); try $r<a b> = 1, 2';
