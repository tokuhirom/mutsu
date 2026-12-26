use Test;

# Named arguments, sprintf flags and Unicode properties, as Rakudo answers them.
plan 13;

sub message(&code) {
    my $result = try code();
    ($result ~~ Failure ?? $result.exception !! $!).message.subst("\n", " ", :g)
}

subtest 'grep and first refuse adverbs that exclude each other' => {
    plan 11;
    throws-like { (1, 2, 3).grep(* > 1, :k, :v) }, X::Adverb;
    is message({ (1, 2, 3).grep(* > 1, :k, :v) }),
        "Unsupported combination of adverbs ('k', 'v') passed to grep on 'List'.", 'grep';
    is message({ grep(* > 1, (1, 2, 3), :p, :kv) }),
        "Unsupported combination of adverbs ('kv', 'p') passed to grep on 'List'.", 'grep as a function';
    is message({ (1, 2, 3).grep(* > 1, :k, :zzz) }),
        "Unexpected adverb 'zzz' and unsupported combination of adverbs ('k') passed to grep on 'List'.",
        'one it does not know';
    is message({ (1, 2, 3).grep(* > 1, :!v) }),
        "Unexpected adverb 'v' passed to grep on 'List'.", 'a negated :v';
    is message({ (1, 2, 3).first(* > 1, :k, :v) }),
        "Unsupported combination of adverbs ('k', 'v') passed to first on 'List'.", 'first';
    is message({ first(* > 1, (1, 2, 3), :k, :p) }),
        "Unsupported combination of adverbs ('k', 'p') passed to first on 'List'.", 'first as a function';
    is message({ (1, 2, 3).first(* > 1, :k, :p, :end) }),
        "Unsupported combination of adverbs ('k', 'p') passed to first :end on 'List'.", 'first :end';
    is message({ (1, 2, 3).first(* > 1, :!v) }), 'Specified a negated :v adverb', 'first :!v';
    my $failure = (1, 2, 3).first(* > 1, :k, :kv);
    isa-ok $failure, Failure, 'first fails, it does not throw';
    $failure.so;
    is-deeply (1, 2, 3).grep(* > 1, :!k), (2, 3).Seq, 'a negated adverb alone';
}

subtest 'a value that is no Callable is no :as, :with or :by' => {
    plan 8;
    is-deeply (1, 2, 1).unique(:as(1)), (1, 2).Seq, 'unique :as';
    is-deeply (1, 2, 1).unique(:with(1)), (1, 2).Seq, 'unique :with';
    is-deeply unique(1, 2, 1, :as(3)), (1, 2).Seq, 'unique as a function';
    is-deeply (1, 2, 1).repeated(:as("a")), (1,).Seq, 'repeated :as';
    is-deeply (1, 1, 2).squish(:as(1)), (1, 2).Seq, 'squish :as';
    dies-ok { (1, 1, 2).squish(:with(3)).eager }, 'squish has no candidate without :with';
    is max(1, 2, :by(3)), 2, 'max :by';
    is-deeply (1, -1, 2).unique(:as(*.abs)), (1, 2).Seq, 'a Callable is still used';
}

subtest 'rotate ignores a named argument' => {
    plan 2;
    is-deeply (1, 2, 3).rotate(1, :x), (2, 3, 1).Seq, 'after the count';
    is-deeply [1, 2, 3].rotate(:x), (2, 3, 1).Seq, 'alone';
}

subtest 'a count that is no Int' => {
    plan 15;
    for Inf, NaN -> $n {
        dies-ok { (1, 2, 3).rotate($n).eager }, "rotate($n)";
        dies-ok { (1, 2, 3).skip($n).eager }, "skip($n)";
        throws-like { (1, 2, 3).combinations($n).eager }, X::Numeric::CannotConvert, "combinations($n)";
        throws-like { "abc".substr($n).Str }, X::Numeric::CannotConvert, "substr($n)";
    }
    dies-ok { (1, 2, 3).head(NaN).eager }, 'head(NaN)';
    throws-like { (1, 2, 3).tail(NaN).eager }, X::Numeric::CannotConvert, 'tail(NaN)';
    throws-like { (1, 2, 3).pick(NaN).eager }, X::Numeric::CannotConvert, 'pick(NaN)';
    throws-like { (1, 2, 3).roll(-Inf).eager }, X::Numeric::CannotConvert, 'roll(-Inf)';
    is-deeply (1, 2, 3).head(Inf), (1, 2, 3).Seq, 'head(Inf) takes everything';
    is-deeply (1, 2, 3).tail(Inf), (1, 2, 3).Seq, 'tail(Inf) too';
    is-deeply ().skip(Inf), ().Seq, 'nothing to skip';
}

subtest 'combinations of nothing' => {
    plan 4;
    is-deeply ().combinations(1), ((),).Seq, 'of one';
    is-deeply [].combinations(5), ((),).Seq, 'of five';
    is-deeply combinations(0, 1), ().Seq, 'the function counts';
    is-deeply (1, 2).combinations(5), ().Seq, 'of more than there are';
}

subtest 'match :nth' => {
    plan 5;
    throws-like { "abc".match(/x/, :nth(0)) }, Exception, message => /':nth(0)'/, 'nothing matches';
    throws-like { "abc".match(/x/, :nth(0, 1)).elems }, Exception, message => /':nth(0)'/, 'in a list';
    throws-like { "abc".match(/x/, :nth(-1)) }, Exception, message => /':nth(-1)'/, 'below zero';
    nok "abc".match(/b/, :g, :nth(2)).defined, ':g with a match that is missing';
    is-deeply "abc".match(/x/, :nth(1, 2)).elems, 0, 'a list of missing ones';
}

subtest 'sprintf' => {
    plan 8;
    is sprintf('%05s|', -1), '000-1|', 'a string is padded before its sign';
    is sprintf('%05s|', '+1'), '000+1|', 'or a plus';
    is sprintf('%05d|', -1), '-0001|', 'a number after it';
    is sprintf('%+f|% g|%+e|', NaN, NaN, NaN), '+NaN| NaN|+NaN|', 'the sign of NaN';
    is sprintf('%+08.2f|', NaN), '+0000NaN|', 'padded';
    is sprintf('%+f|', -Inf), '-Inf|', 'an infinite number has its own';
    throws-like { sprintf('%.3u', 1) }, X::Str::Sprintf::Directives::Unsupported, '%u takes no precision';
    throws-like { sprintf('%.1c', 65) }, X::Str::Sprintf::Directives::Unsupported, 'nor does %c';
}

subtest 'wordcase' => {
    plan 4;
    is "\x[2160]ab".wordcase, "\x[2160]Ab", 'a numeral starts no word';
    is "\x[24D0]bc".wordcase, "\x[24D0]Bc", 'nor does a circled letter';
    is "a\xB2b".wordcase, "A\xB2B", 'a superscript ends one';
    is "it's a_b 1ab x\x[301]b".wordcase, "It's A_b 1Ab X\x[301]b", 'plain words';
}

subtest 'samemark of a text that begins with a mark' => {
    plan 2;
    is-deeply "\x[300]a".samemark("\xE9").NFD.list, (0x300, 0x301, 0x61, 0x301), 'the mark is a base';
    is-deeply "a\x[300]".samemark("e"), "a", 'a mark on a letter goes';
}

subtest 'uniprop' => {
    plan 8;
    is 0x3042.uniprop('Line_Break'), 'ID', 'a kana';
    is 0x0E01.uniprop('Line_Break'), 'SA', 'a Thai letter';
    is 0x05D0.uniprop('Line_Break'), 'HL', 'a Hebrew letter';
    is 0xAC01.uniprop('Line_Break'), 'H3', 'a Hangul syllable';
    is 0x3042.uniprop('East_Asian_Width'), 'W', 'wide';
    is 0x20A9.uniprop('East_Asian_Width'), 'H', 'half width';
    is 0xA1.uniprop('East_Asian_Width'), 'A', 'ambiguous';
    is 0x5D0.uniprop('East_Asian_Width'), 'N', 'neutral';
}

is-deeply ("\x[E33]a".raku, "\x[EB3]".raku), ("\"\x[E33]a\"", "\"\x[EB3]\""),
    'the vowels AM stand alone in .raku';

is-deeply (set(1, 2).pick(-Inf).elems, set().roll(-Inf).elems, ().pick(-Inf).elems), (0, 0, 0),
    'a Set and an empty list take -Inf as no count';
throws-like { (1, 2).pick(-Inf) }, X::Numeric::CannotConvert, 'a list does not';
