use Test;

plan 18;

# A slice that names no element of an undefined variable, or an endless one, stores nothing.

is do { my $r; $r[0..*] = 7,8; ($r.raku).gist }, 'Any',
    'my $r; $r[0..*] = 7,8';
is do { my $r; $r[0..Inf] = 7,8; ($r.raku).gist }, 'Any',
    'my $r; $r[0..Inf] = 7,8';
is do { my $r; $r[1..*] = 7,8; ($r.raku).gist }, 'Any',
    'my $r; $r[1..*] = 7,8';
is do { my $r; $r[0..^*] = 7,8; ($r.raku).gist }, 'Any',
    'my $r; $r[0..^*] = 7,8';
is do { my $r; $r[^Inf] = 7,8; ($r.raku).gist }, 'Any',
    'my $r; $r[^Inf] = 7,8';
is do { my $r; $r[0..*-1] = 7,8; ($r.raku).gist }, 'Any',
    'my $r; $r[0..*-1] = 7,8';
is do { my $r; $r[0..1] = 7,8; ($r.raku).gist }, '$[7, 8]',
    'my $r; $r[0..1] = 7,8';
is do { my $r; $r[lazy 0..3] = 7,8; ($r.raku).gist }, 'Any',
    'my $r; $r[lazy 0..3] = 7,8';
is do { my $r; $r[0,1...*] = 7,8; ($r.raku).gist }, 'Any',
    'my $r; $r[0,1...*] = 7,8';
is do { my $r = []; $r[0..*] = 7,8; ($r.raku).gist }, '$[]',
    'my $r = []; $r[0..*] = 7,8';
is do { my $r = [1,2,3]; $r[1..*] = 7,8; ($r.raku).gist }, '$[1, 7, 8]',
    'my $r = [1,2,3]; $r[1..*] = 7,8';
is do { my $r = [1,2,3]; $r[1..*] = 7; ($r.raku).gist }, '$[1, 7, Any]',
    'my $r = [1,2,3]; $r[1..*] = 7';
is do { my $r; $r[-1..*] = 7,8; ($r.raku).gist }, 'Any',
    'my $r; $r[-1..*] = 7,8';
is do { my $r; $r{"a".."c"} = 7,8; ($r.raku).gist }, '${:a(7), :b(8), :c(Any)}',
    'my $r; $r{"a".."c"} = 7,8';
is do { my $r; $r["1".."3"] = 7,8; ($r.raku).gist }, '$[Any, 7, 8, Any]',
    'my $r; $r["1".."3"] = 7,8';
is do { my $r; my $q := $r; $q[0..*] = 7,8; ($r.raku).gist }, 'Any',
    'my $r; my $q := $r; $q[0..*] = 7,8';
is do { my $r; $r[()] = 7,8; ($r.raku).gist }, 'Any',
    'my $r; $r[()] = 7,8';
is do { my $r; my @k; $r[@k] = 7,8; ($r.raku).gist }, 'Any',
    'my $r; my @k; $r[@k] = 7,8';
