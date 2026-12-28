use v6;
use Test;

# Core methods given an undefined argument (#25189).

sub quiet(&code) {
    my @warned;
    my $value;
    {
        $value = code;
        CONTROL { when CX::Warn { @warned.push(.message); .resume } }
    }
    $value, @warned.elems
}

is-deeply quiet({ "a".IO.add(Any).Str }), ("a", 1), 'IO::Path.add reads an undefined child as ""';
is-deeply quiet({ "a".IO.add("b", Any).Str }), ("a/b/", 1), 'an undefined last child leaves the slash';
is-deeply quiet({ "a".IO.add(Any, "b").Str }), ("a/b", 1), 'an undefined first child adds nothing';
is-deeply quiet({ "a/b".IO.child(Int).Str }), ("a/b", 1), 'IO::Path.child warns';
throws-like { "a".IO.child(Mu) }, X::TypeCheck::Binding::Parameter, 'IO::Path.child takes an Any';
is-deeply quiet({ "a/b".IO.sibling(Any).Str }), ("a", 1), 'IO::Path.sibling warns';
dies-ok { "a/b".IO.sibling(Str) }, 'IO::Path.sibling refuses Str';
is-deeply quiet({ "a/b".IO.relative(Any) }), ("a/b", 1), 'IO::Path.relative warns';
throws-like { IO::Path.new(Any) }, X::Multi::NoMatch, 'IO::Path.new(Any)';

is Blob.new(97, 98).decode(Any), "ab", 'Blob.decode(Any) reads utf-8';
is-deeply quiet({ ("abc" ~~ /b/).replace-with(Any) }), ("ac", 1), 'Match.replace-with(Any)';
is-deeply quiet({ <a b>.BagHash.grabpairs(Any).elems }), (0, 1), 'BagHash.grabpairs(Any)';
is-deeply quiet({ (1, 2, 3).atan2(Int) }), ((1, 2, 3).atan2(0), 1), 'List.atan2(Int)';
is-deeply quiet({ Version.new(Any).parts.elems }), (0, 1), 'Version.new(Any) has no part';
dies-ok { Version.new(Str) }, 'Version.new(Str)';
dies-ok { Instant.from-posix(Any) }, 'Instant.from-posix(Any)';
is-deeply quiet({ Instant.from-posix(Str).to-posix[0].Int }), (0, 2), 'Str warns on both numeric reads';
is-deeply quiet({ Instant.from-posix(Nil).to-posix[0].Int }), (0, 2), 'Nil warns on both numeric reads';
throws-like { Instant.from-posix(Date) }, X::Method::NotFound, 'Date has no floor';
throws-like { Instant.from-posix(Bool) }, X::Parameter::InvalidConcreteness, 'Bool needs an instance for floor';
throws-like { Int.combinations(Str) }, X::AdHoc,
    message => "Cannot create an Int from a 'Str' type object", 'Str cannot supply the subset size';
is-deeply quiet({ Int.combinations(Any).elems }), (1, 1), 'Any warns and selects the empty subset';
throws-like { Int.fmt(Any) }, X::Multi::NoMatch, 'Any does not match the format parameter';
is slip(1,2).tree(-> $x { $x.^name }), 'Slip', 'tree passes the whole Slip';
throws-like { slip(1,2).tree(-> $a, $b { 1 }) }, X::AdHoc,
    message => /'Too few positionals'/, 'a Slip receiver supplies only one argument';
is (-> $a, $b { $a + $b })(|slip(1,2)), 3, 'an explicit slip still spreads';

is-deeply quiet({ Int.head(Any).elems }), (0, 1), 'Int.head(Any) takes none';
throws-like { Any.sort(Any) }, X::Multi::NoMatch, 'Any.sort(Any)';

{
    my @a = 1, 2, 3;
    throws-like { @a.splice(-> $a, $b { 1 }) }, Exception, message => /'Too few positionals'/,
        'splice passes on the error of its block';
    is-deeply @a, [1, 2, 3], '... and leaves the array';
    throws-like { Blob.new(1, 2, 3).subbuf(-> $a, $b { 1 }) }, Exception,
        message => /'Too few positionals'/, 'subbuf passes it on too';
    is-deeply Blob.new(1, 2, 3).subbuf(*-2), Blob.new(2, 3), 'a WhateverCode still counts from the end';
}

{
    my int @a = 1, 2, 3;
    @a.unshift([8, 9]);
    is-deeply @a.List, (8, 9, 1, 2, 3), 'a native array unshifts the elements of an Array';
}

is-deeply Order.AT-KEY("a"), Any, 'AT-KEY of an enum type';
is-deeply Order.EXISTS-KEY("a"), False, 'EXISTS-KEY of an enum type';

done-testing;
