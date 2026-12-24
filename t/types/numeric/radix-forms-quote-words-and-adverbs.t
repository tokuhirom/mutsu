use Test;

# Numbers with a radix, the words of `« »`, and the adverbs of quotes and
# regexes, as Rakudo reads them (https://github.com/tokuhirom/mutsu/issues/23528).

plan 9;

sub ex-of($code) {
    try EVAL $code;
    $! ?? "{$!.^name}|{$!.message.lines[0]}" !! 'no error'
}

subtest 'a radix form in a string' => {
    is-deeply +':16<ff>', 255, ':16<ff>';
    is-deeply +':2<1.1>', 1.5, 'with a fraction';
    is-deeply +'-:16<ff>', -255, 'negative';
    is-deeply +':16<f_f>', 255, 'with an underscore';
    is-deeply +"\x[666]\x[667]", 67, 'digits of another script';
    for ':37<1>', ':2<12>', ':16<>', ':16<1__0>', '0x', '1 2' -> $bad {
        my $got = $bad.Numeric;
        isa-ok $got, Failure, "$bad is no number";
        $got.so;
    }
    given ':2<12>'.Numeric {
        isa-ok .exception, X::Str::Numeric, 'the class of the exception';
        is .exception.reason, "malformed ':2' style radix number, expecting '>' after the body", 'its reason';
        .so;
    }
}

subtest 'radix literals' => {
    is-deeply <:16<ff>>, IntStr.new(255, ':16<ff>'), 'as a word';
    is-deeply < -:16<ff> 1 >, (IntStr.new(-255, '-:16<ff>'), IntStr.new(1, '1')), 'as a negative word';
    is ex-of(':16<g>').split('|')[1],
        "Cannot convert string to number: malformed base-16 number in '<HERE>g' (indicated by <HERE>)",
        'a digit that is too large';
    like ex-of(':16<1__0>'), /^ 'X::Syntax::Malformed|'/, 'two underscores';
    like ex-of(':37<1>'), /'Radix 37 out of range (allowed: 2..36)'/, 'a radix that is too large';
}

subtest ':16($text)' => {
    is-deeply :16('ff'), 255, 'text';
    is-deeply :16(':8<17>'), 15, 'text that names its radix';
    is-deeply :16('0b1'), 177, 'a prefix whose letter is a digit';
    is-deeply :8('0x1f'), 31, 'a prefix whose letter is no digit';
    throws-like { :16(12) }, X::Numeric::Confused, 'a number';
}

subtest 'parse-base answers a Failure' => {
    for 'xyz', '', '1.2.3' -> $text {
        my $got = $text.parse-base(16);
        isa-ok $got, Failure, "'$text'";
        isa-ok $got.exception, X::Str::Numeric, "'$text': its exception";
        $got.so;
    }
    my $got = '1'.parse-base(37);
    isa-ok $got, Failure, 'a radix out of range';
    $got.so;
    is-deeply 'ff.8'.parse-base(16), 255.5, 'a good one';
}

subtest 'an interpolation belongs to its word' => {
    my %h = a => 'x', 'b c' => 'y';
    my @a = 1, 2;
    is-deeply «{ 'a' ~ 'b' }», 'ab', 'a closure with blanks';
    is-deeply «%h{ "a" }», 'x', 'a hash subscript';
    is-deeply «%h{ "b c" }», 'y', 'a quoted key with a blank';
    is-deeply «@a[ 0 ] b», (IntStr.new(1, '1'), 'b'), 'an array subscript';
    is-deeply «{ 5, "6 7" }», (IntStr.new(5, '5'), IntStr.new(6, '6'), IntStr.new(7, '7')), 'a list is cut into words';
    is-deeply qqww{ @a[ 1 ] "x y" }, ('2', 'x y'), 'qqww';
}

subtest 'quoted words' => {
    is-deeply «"5" 'a b'», (IntStr.new(5, '5'), 'a b'), 'a number in quotes';
    my $n = 7;
    is-deeply «"$n" x», (IntStr.new(7, '7'), 'x'), 'one known at run time';
    my $empty = '';
    is-deeply «$empty x», 'x', 'one word is left';
    is-deeply «:16<ff> x», (IntStr.new(255, ':16<ff>'), 'x'), 'a radix form';
    my class Named { method Str { 'nm 2' } }
    my $object = Named.new;
    is-deeply «$object», ('nm', IntStr.new(2, '2')), 'an object gives its Str';
    dies-ok { my $v = Failure.new('bad'); my @w = «{$v} a» }, 'a Failure is thrown';
}

subtest 'the val adverb' => {
    is-deeply q:v<1>, IntStr.new(1, '1'), 'q:v';
    is-deeply Q:v<1/2>, RatStr.new(0.5, '1/2'), 'Q:v';
    is-deeply qq:v<{1}2>, IntStr.new(12, '12'), 'qq:v';
    is-deeply q:val/x/, 'x', 'text that is no number';
    is-deeply q:v:w<1 2>, ('1', '2'), 'words cut after it';
    is-deeply q:w:v<1 2>, (IntStr.new(1, '1'), IntStr.new(2, '2')), 'words cut before it';
}

subtest 'quote adverbs' => {
    is Q:qq<a\\b{1}>, 'a\b1', 'Q:qq reads closures';
    is ex-of('q:nope<a>'), 'X::Comp::AdHoc|Unrecognized adverb: :nope', 'an unknown one';
    is ex-of('q:q<a>'), 'X::Comp::AdHoc|Too late for :q', 'q again';
    is ex-of('Q:q:qq<a>'), 'X::Comp::AdHoc|Too late for :qq', 'qq after q';
    is ex-of('qq:!b<a>'), "X::Syntax::NegatedPair|Argument not allowed on negated pair with key 'b'",
        'a negated one before <';
    is qq:!c/{1}\t/, "\{1}\t", 'a negated one before /';
    like ex-of('my %h = :2x(5)'), /'Extra argument not allowed; pair already has argument of 2'/,
        'a pair with a number and an argument';
}

subtest 'regex adverbs' => {
    for <g ov ex c p nth(2) x(2) foo> -> $adverb {
        my $name = $adverb.comb(/^\w+/)[0];
        like ex-of("rx:$adverb/x/"), /"Adverb $name not allowed on rx"/, "rx:$adverb";
    }
    like ex-of('m:foo/x/'), /'Adverb foo not allowed on m'/, 'm:foo';
    like ex-of('$_ = "x"; s:ov/x/y/'), /'Adverb ov not allowed on s'/, 's:ov';
    is ('aXa' ~~ m:i:g/x/).elems, 1, 'm takes the match-time ones';
}
