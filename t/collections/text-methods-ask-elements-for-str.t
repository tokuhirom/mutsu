use Test;

# The text methods of a list, a hash or a pair ask each element for its `Str`
# (#25105).

plan 6;

my class C { method Str { "cc" } }

subtest 'a list with an object in it' => {
    plan 13;
    my @a = C.new, 1;
    is @a.uc, 'CC 1', 'uc';
    is @a.chars, 4, 'chars';
    is-deeply @a.words, ('cc', '1').Seq, 'words';
    is-deeply @a.comb(/c/), ('c', 'c').Seq, 'comb with a pattern';
    is-deeply @a.split(' '), ('cc', '1').Seq, 'split';
    is @a.match(/c+/).Str, 'cc', 'match';
    is @a.subst('cc', 'd'), 'd 1', 'subst';
    is @a.trans('c' => 'd'), 'dd 1', 'trans';
    ok @a.starts-with('cc'), 'starts-with';
    ok @a.substr-eq('cc', 0), 'substr-eq';
    is @a.IO.Str, 'cc 1', 'IO';
    my @nested = [C.new, 2], 1;
    is @nested.uc, 'CC 2 1', 'an object in a nested list';
    is @a.lines, 'cc 1', 'lines';
}

subtest 'the routines' => {
    plan 9;
    my @a = C.new, 1;
    is uc(@a), 'CC 1', 'uc';
    is tc(@a), 'Cc 1', 'tc';
    is chars(@a), 4, 'chars';
    is flip(@a), '1 cc', 'flip';
    is substr(@a, 1), 'c 1', 'substr';
    is-deeply words(@a), ('cc', '1').Seq, 'words';
    is-deeply split(' ', @a), ('cc', '1').Seq, 'split';
    is-deeply comb(/c/, @a), ('c', 'c').Seq, 'comb';
    is uniname(@a), 'LATIN SMALL LETTER C', 'uniname';
}

subtest 'other lists' => {
    plan 8;
    is slip(C.new, 1).uc, 'CC 1', 'a Slip';
    is (C.new, 1).Seq.uc, 'CC 1', 'a Seq';
    my @shaped[2] = C.new, 1;
    is @shaped.uc, 'CC 1', 'a shaped array';
    my @plain[2] = 5, 1;
    is @plain.flip, '1 5', 'a shaped array of numbers';
    is-deeply @plain.words(1), ('5',).Seq, '... words with a limit';
    my int @native[2] = 5, 1;
    is @native.chars, 3, 'a shaped native array';
    my @grid[2;2] = (5, 1), (2, 3);
    is @grid.uc, '5 1 2 3', 'one of two dimensions';
    is-deeply @grid.words, ('5', '1', '2', '3').Seq, '... its words';
}

subtest 'a hash and a pair' => {
    plan 4;
    is {a => C.new}.uc, "A\tCC", 'uc of a hash';
    is {a => C.new}.chars, 4, 'chars';
    is %(a => C.new).subst('cc', 'd'), "a\td", 'subst';
    is (a => C.new).Str, "a\tcc", 'the Str of a pair, which has no uc';
}

subtest 'an undefined element warns and is empty' => {
    plan 6;
    sub warned(&code) {
        my $warnings = 0;
        my $answer = code();
        CONTROL { when CX::Warn { $warnings++; .resume } }
        ($answer, $warnings)
    }
    is-deeply warned({ {k => Any}.uc }), ("K\t", 1), 'in a hash';
    is-deeply warned({ (k => Any).Str }), ("k\t", 1), 'in a pair';
    is-deeply warned({ [Any, 1].uc }), (' 1', 1), 'in an array';
    is-deeply warned({ (1, (Any, 2)).uc }), ('1  2', 1), 'in a nested list';
    is-deeply warned({ slip(Any, 1).chars }), (2, 1), 'in a Slip';
    is-deeply warned({ [Any].Slip.uc }), ('', 1), 'alone in a Slip';
}

subtest 'a buffer has no text' => {
    plan 3;
    throws-like { [Blob.new(3),].uc }, X::Buf::AsStr, 'in an array';
    throws-like { (Blob.new(3),).words }, X::Buf::AsStr, 'in a list';
    throws-like { %(k => Blob.new(3)).chars }, X::Buf::AsStr, 'in a hash';
}
