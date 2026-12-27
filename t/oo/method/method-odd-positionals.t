use v6;
use Test;

# Core methods given a count or a kind of argument they do not take (#25173).

plan 28;

# `Hash` declares `push` and `append` for its type object too.
{
    my $h = Hash;
    quietly $h.push(0);
    ok $h === Hash, 'a Hash type object is not made into an Array by push';
    quietly $h.append(5);
    ok $h === Hash, 'nor by append';
    ok $h.push() === Hash, 'push without arguments returns the type object';
    ok $h.push(()) === Hash, 'so does an empty list';
    dies-ok { $h.push("a", 1) }, 'a key with a value has nothing to go to';
    dies-ok { $h.push: (a => 1) }, 'nor has a pair';
    my %of = a => Hash;
    quietly %of<a>.push(0);
    ok %of<a> === Hash, 'an element that holds the type object';
    my $a = Any;
    $a.push(0);
    is-deeply $a, [0], 'Any still becomes an Array';
    my class Own is Hash { method push(|) { "own" } }
    my $o = Own;
    is $o.push(1), "own", 'a push of the class itself is called';
}

throws-like { Instant.from-posix(1, 2) }, X::Multi::NoMatch, 'from-posix(Int, Int)';
throws-like { Instant.from-posix() }, X::Multi::NoMatch, 'from-posix()';
ok Instant.from-posix(10, True) ~~ Instant, 'from-posix(Int, Bool)';

throws-like { "a/b".IO.parent(1, 2) }, X::Multi::NoMatch, 'IO::Path.parent(1, 2)';
throws-like { "a/b".IO.absolute(1, 2) }, X::Multi::NoMatch, 'IO::Path.absolute(1, 2)';

throws-like { 5.BIND-POS(0, 1) }, X::Bind, 'Int.BIND-POS';
throws-like { {a => 1}.BIND-POS(0, 1) }, X::Bind, 'Hash.BIND-POS';
throws-like { "a".BIND-KEY(0, 1) }, X::Bind, message => /'Cannot bind to Str'/, 'Str.BIND-KEY';
throws-like { (1, 2).BIND-KEY(0, 1) }, X::Bind, message => /'Cannot bind to List'/, 'List.BIND-KEY';

throws-like { 5.combinations(1, 2) }, X::Multi::NoMatch, 'Int.combinations(1, 2)';
throws-like { "ab".permutations(1) }, X::Multi::NoMatch, 'Str.permutations(1)';

is Blob.new(1, 2, 3).join(*), "1*2*3", 'Blob.join(*)';
is Blob.new(1, 2, 3).join(5), "15253", 'Blob.join(5)';

"abc" ~~ /(b)/;
is $/.gist(0), $/.gist, 'Match.gist(0)';
is $/.gist(2), "=> ｢b｣\n   0 => ｢b｣\n", 'Match.gist(2) is a nested capture';

isa-ok <42>.indent(0), IntStr, 'IntStr.indent(0) returns its invocant';

my role R { }
is (\(1, :a) but R).raku, 'Capture+{R}.new(list => (1), hash => {:a})', 'a Capture with a role';
is (\() but R).raku, 'Capture+{R}.new', 'an empty one';
is X::AdHoc.from-slurpy(1, "b").payload.raku,
    'Capture+{X::AdHoc::SlurpySentry}.new(list => (1, "b"))', 'the payload of from-slurpy';
