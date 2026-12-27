use Test;

# A Pair whose value is a list, an unreadable file and a primed routine (#25059).

plan 13;

is (:a(1, 2)).fmt("%s %s %s"), "a 1 2", 'Pair.fmt spreads a list';
is (:a($(1, 2))).fmt("%s-%s"), "a-1 2", '... but not an itemized one';
throws-like { (:a(1, 2)).fmt("%s-%s") }, X::Str::Sprintf::Directives::Count,
    'too few directives for it';
throws-like { (:a([1, 2])).fmt }, X::Str::Sprintf::Directives::Count,
    '... in the default format too';
is {a => (1, 2)}.fmt("%s %s"), "a 1 2", 'Hash.fmt keeps the value together';

throws-like { (:a(:b)).Bag }, X::Multi::NoMatch, 'a Pair is no weight of a Bag';
throws-like { (a => (b => 1),).Mix }, X::Multi::NoMatch, '... nor of a Mix';

throws-like { "/".IO.comb }, X::IO::Directory, 'IO::Path.comb of a directory';
throws-like { "/no/such/file".IO.comb }, X::AdHoc, message => /'Failed to open file'/,
    '... of a file that is not there';

sub f($a, $b --> Int) { $a + $b }
is &f.assuming(1).signature.raku, ':($b)', 'a primed routine declares no return type';
ok &f.assuming(1).returns =:= Mu, '... and .returns is Mu';
is &f.assuming(1)(2), 3, '... and it runs';
throws-like { &f.readonly }, X::Method::NotFound, 'a Routine has no .readonly';
