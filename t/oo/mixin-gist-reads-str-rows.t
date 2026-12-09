use Test;

# Rakudo's `Numeric.gist` and `Dateish.gist` are `self.Str`, so a role mixed
# into a number, an `Instant`/`Duration` or a `Date`/`DateTime` that declares
# `Str` changes its `gist`; a `List`'s, a `Str`'s or a `Bool`'s `gist` is its
# own and ignores the role's `Str` (ADR-11276 §9.237).

plan 20;

role S { method Str { 'S!' } }
role R { }

is (42 but S).gist,             'S!', 'Int';
is (4.2 but S).gist,            'S!', 'Rat';
is (4e2 but S).gist,            'S!', 'Num';
is ((1+2i) but S).gist,         'S!', 'Complex';
is (42.FatRat but S).gist,      'S!', 'FatRat';
is ((2**70) but S).gist,        'S!', 'a big Int';
is (Duration.new(3) but S).gist, 'S!', 'Duration';
is (Date.new(2020, 1, 1) but S).gist, 'S!', 'Date';

is (True but S).gist,           'True',  'Bool keeps its own gist';
is ('x' but S).gist,            'x',     'Str keeps its own gist';
is (<1 2> but S).gist,          '(1 2)', 'List keeps its own gist';
is ([1, 2] but S).gist,         '[1 2]', 'Array keeps its own gist';

my $v = 42 but S;
my $m = 'gist';
is $v."$m"(), 'S!', 'a dynamic name';
is [$v].gist, '[S!]', 'an element of a list';
is $v.Str,    'S!', 'the role Str itself';

is (42 but R).gist,   '42',  'a role without Str';
is (4.5 but R).gist,  '4.5', 'a role without Str, Rat';
is (42 but 'x').gist, 'x',   'a mixed-in Str value';
is (Date.new(2020, 1, 1) but R).gist, '2020-01-01', 'a Date with a role without Str';

my %h is default(5 but S);
is %h<a>.gist, 'S!', 'a hash element default that mixes in Str';
