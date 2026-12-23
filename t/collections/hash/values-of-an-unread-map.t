use Test;

# `.values` of a `.map`/`.grep` that has not run yet (#23378).
plan 6;

is-deeply (1..3).map(* + 1).values.List, (2, 3, 4), '.map.values';
is (1..3).grep(* > 1).values.elems, 2, '.grep.values.elems';
my $v = (1..3).map({ $_ }).List;
is $v.values.elems, 3, 'values of a List over a map';
is $v.values.elems, 3, 'read again';
sub s(Mu $v) { my @i; if $v ~~ Positional || $v ~~ Seq { @i.push($_) for $v.list }; @i }
is-deeply s((1..3).map(* + 1).values), [2, 3, 4], 'passed to a sub';
is Rakudo::Internals::JSON.to-json({ d => (1..3).map({ $_ }).List }, :!pretty),
    '{"d":[1,2,3]}', 'to-json reads it (#23377)';
