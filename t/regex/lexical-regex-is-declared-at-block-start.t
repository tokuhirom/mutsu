use Test;

# https://github.com/tokuhirom/mutsu/issues/24290
# `&name` of a lexical regex is there from the start of its scope, as `&f` of
# a `my sub` is.
is &foo.raku.trim, 'regex foo { b }', '&name ahead of `my regex`';
ok 'abc' ~~ &foo, 'and it matches';
my regex foo { b };
is &foo.name, 'foo', '&name after the declaration';

{
    is &tok.name, 'tok', 'ahead of `my token` in a block';
    ok 'ab' ~~ / <&tok> b /, 'called from a pattern';
    my token tok { a };
}

sub in-routine {
    my $early = &rul;
    my rule rul { a b };
    $early.raku.trim ~ ' ' ~ ('x a b' ~~ $early).Str
}
is in-routine, 'rule rul { a b } a b', 'ahead of `my rule` in a routine';

for 1, 2 -> $n {
    my $v = "x$n";
    my regex closing { $v };
    is ~('x1x2' ~~ &closing), "x$n", "a regex still closes over the variables of its block ($n)";
}

done-testing;
