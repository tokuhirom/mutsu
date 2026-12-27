use Test;

# Topics of `~~` that a Capture, a Pair, a Range, a Signature or a pattern
# reads in its own way (#25240).

plan 3;

subtest 'smartmatch against a Capture' => {
    nok 1 ~~ \(1), 'a number is no Capture';
    nok (1, 2) ~~ \(1, 2), 'nor is a list';
    ok \(1, 2) ~~ \(1, 2), 'a Capture matches its equal';
    nok \(1) ~~ \(1.0), 'by eqv';
}

subtest 'smartmatch against a Pair' => {
    ok NaN ~~ :so, 'NaN is asked for its truth';
    nok (1, 2) ~~ (:d, :e), 'an element without the method does not match';
    nok Nil ~~ (a => 1), 'Nil answers Nil for any method';
    ok Nil ~~ (:!a), 'which is false';
}

subtest 'other smartmatches' => {
    ok v1.2 ~~ 1 .. 3, 'a Version in a range of numbers';
    nok v7 ~~ 1 .. 3, 'one outside';
    ok buf8.new(1, 2) ~~ :($, $), 'a Buf against a signature';
    is-deeply (Mu ~~ /a/), False, 'Mu has no text';
    throws-like { Failure.new('oops') ~~ 'x' }, Exception, message => /oops/,
        'a Failure throws where its text is read';
}
