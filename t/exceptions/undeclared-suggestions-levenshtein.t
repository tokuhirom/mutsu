use Test;

# #20056: the "Did you mean" suggestions for an undeclared variable or routine
# follow rakudo's heuristic (RakuAST::Resolver's levenshtein evaluator).
# - The distance is a weighted edit distance: case 0.1, sigil for sigil 0.5,
#   `-`/`_` 0.5, an adjacent swap 1.
# - It is divided by the name's length, and three tiers are offered: up to
#   0.1, 0.2 and 0.35.
# - A variable's candidates are every name in scope, the setting's routines
#   (`&print`) and types (`Int`) included.
# rakudo orders same-tier suggestions by hash order, so the order of several
# suggestions is not pinned. Expectations are rakudo 2026.11's.

plan 16;

sub eval-message(Str:D $code) {
    try EVAL $code;
    $!.message
}

sub suggested(Str:D $code) {
    my $m = eval-message($code).subst("\n", ' ', :g).trim;
    $m ~~ / 'Did you mean' [' any of these:']? \s* (.+) '?' $ / ?? ~$0 !! ''
}

is suggested('say $pritn'), "'&print'", 'a variable typo finds a routine';
is suggested('say $nope').split(', ').sort, ("'&none'", "'&note'"), '... several of them';
is suggested('say $nt').split(', ').sort, ("'Int'", "'int'"), '... or a type';
is suggested('my $abc; say $abd'), "'\$abc'", 'a declared variable';
is suggested('my @barf; say $barf'), "'\@barf'", 'a variable of another sigil';
like eval-message('say $sya'), /'Perhaps you forgot a ' \' 'sub' \'/,
    'a swap in a short name is too far';
like eval-message('say $abd'), /'Perhaps you forgot'/, '... as is a change of one letter in three';

is suggested('sya(1)'), "'say'", 'a routine typo, two letters swapped';
is suggested('beign'), "'sign'", 'a routine typo, a letter dropped and changed';
is suggested('sub greeting {}; greetng()'), "'greeting'", "the unit's own routine";
is suggested('length("a")'), "'elems', 'chars', 'codes'", 'length points at its replacements';
is suggested('zyzzyx()'), '', 'nothing close, nothing suggested';

# The message is wrapped at rakudo's width, suggestions included.
{
    my $m = eval-message('say $nope');
    ok $m.lines.elems == 2, 'a long message is wrapped';
    ok $m.lines.all.chars <= 72, '... at 72 columns';
    is $m.lines[0], "Variable '\$nope' is not declared. Did you mean any of these: '&" ~ $m.lines[0].substr(*-6),
        '... after the first suggestion';
}

is eval-message('say $zzzzqq'),
    "Variable '\$zzzzqq' is not declared. Perhaps you forgot a 'sub' if this\nwas intended to be part of a signature?",
    'the no-suggestion text';
