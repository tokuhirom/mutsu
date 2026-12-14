use lib 't/lib';
use Test;

# A `<name>` call that reaches a wrapped lexical token runs its wrapper, and
# the object the wrapper returns (`$m but Role`) is the capture the caller
# files (#22259, Regex::FuzzyToken). Values are rakudo's.

plan 14;

role Fz[$c, $f] { method fuzz { $f }; method Str { $c } }

{
    my token fy { \w+ }
    my @seen;
    &fy.wrap(sub (|) { @seen.push: 'w'; my $m = callsame; $m ?? $m but Fz['C', 'F'] !! $m });
    grammar B2 { token TOP { "x " $<r>=<fy> } }
    my $m = B2.parse("x Dancer");
    ok $m, 'a grammar calls the wrapped lexical token';
    is @seen.elems, 1, 'its wrapper ran once';
    is $m<r>.Str, 'C', "the wrapper's mixin is the filed capture";
    is $m<r>.fuzz, 'F', "the mixin's own method reads through the capture";
}

{
    grammar B1 { token fz { \w+ }; token TOP { "x " <fz> } }
    B1.^find_method('fz').wrap(sub (|) { my $m = callsame; $m ?? $m but Fz['C', 'F'] !! $m });
    my $m = B1.parse("x Dancer");
    is $m<fz>.Str, 'C', 'a method-wrapped token files its mixin too';
}

{
    grammar G {
        token fz(*@w) { \w+ <?{ @w.elems == 2 }> }
        token TOP { <fz: 'x', 'y'> }
    }
    G.^find_method('fz').wrap(sub (|c) { callsame });
    ok G.parse("ab"), "callsame passes a slurpy's arguments to the token's code block";
}

{
    my @got;
    grammar R {
        token fz(*@w) { { @got.push: @w.elems; @w.pop if @w.tail ~~ Regex } \w+ <?{ @got.push: @w.elems; True }> }
        token TOP { <fz: <a b>, /x/> }
    }
    ok R.parse("xy"), 'a slurpy holding a Regex binds';
    is-deeply @got, [3, 2], 'both code blocks see one array';
}

{
    grammar A {
        use WrappedFuzzyLikeToken;
        token TOP { $<a>=<fz: <apple melon>, /<.alpha>+/> <.digit>+ }
    }
    grammar B {
        use WrappedFuzzyLikeToken;
        token TOP { $<b>=<fz: <lemon grape>> }
    }
    my $a = A.parse("appel42");
    ok $a, 'an imported wrapped token matches';
    is $a<a>.Str, 'apple', 'its wrapper picked the closest word';
    is $a<a>.seen, 'appel', 'and kept what it saw';
    my $b = B.parse("lemn");
    ok $b, 'a second import wraps its own clone';
    is $b<b>.Str, 'lemon', "each import's wrapper sees its own dynamics";
    nok A.parse("zzzz42"), 'a rejected match stays a failure';
}
