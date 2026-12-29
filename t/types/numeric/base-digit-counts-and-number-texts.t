use Test;

# How `.base` reads and chooses its number of digits, and how texts are read
# as numbers by `.chrs`, the integer operators, `Version.new` and `sprintf`
# (#25500).

plan 9;

subtest 'any value is a number of digits of a Rat' => {
    plan 10;
    is 3.7.base(3, "2"), "10.20", 'a text';
    is 3.7.base(3, 2.9), "10.20", 'a fraction is cut';
    is 3.7.base(3, True), "10.2", 'a Bool';
    is 3.7.base(3, 2e0), "10.20", 'a Num';
    is 3.7.base(3, [1, 2]), "10.20", 'a list';
    is FatRat.new(37, 10).base(3, "2"), "10.20", 'of a FatRat';
    is 3.7.base(10, "2", :no-trailing-zeroes), "3.7", 'beside the adverb';
    is 3.7e0.base(3, "2"), "10.20", 'of a Num';
    is 3.7e0.base(3, 2.9), "10.201", 'a Num makes a digit for each number below it';
    is (quietly 3.7.base(3, Nil)), "11", 'Nil is zero';
}

subtest 'what is no number of digits' => {
    plan 7;
    throws-like { 3.7.base(3, "abc") }, X::Str::Numeric, 'a text that is no number';
    throws-like { 3.7.base(3, Inf) }, X::Numeric::CannotConvert, 'Inf';
    throws-like { 3.7.base(3, Int) }, X::Numeric::Uninitialized, 'Int';
    throws-like { 3.7.base(3, Str) }, Exception, 'Str',
        message => "Cannot create an Int from a 'Str' type object";
    throws-like { 3.7.base(3, "-1").sink }, X::OutOfRange, 'a negative one', got => -1;
    throws-like { 3.7.base(99, "abc").sink }, X::OutOfRange, 'the radix is checked first', got => 99;
    throws-like { 3.7.base("3", 2) }, X::Multi::NoMatch, 'both arguments are named',
        message => /'base(Rat:D: Str:D, Int:D)'/;
}

subtest 'the default number of digits' => {
    plan 8;
    is 0.00001.base(2), "0.000000000000000011", '1/100000 in base 2';
    is 0.00001.base(3), "0.000000000012", '1/100000 in base 3';
    is (1/1000000).base(7), "0.000000055", '1/1000000 in base 7';
    is (1/1000).base(3), "0.00000021", '1/1000 in base 3';
    is (3/65537).base(5), "0.00000033", '3/65537 in base 5';
    is 0.00001.base(10), "0.00001", 'no zeros at the end';
    is (1/3).base(10), "0.333333", 'six for a small denominator';
    is 0.1.base(2), "0.00011", 'and those may end in zeros too';
}

subtest 'chrs reads a text as a number' => {
    plan 6;
    is "0b1000001".chrs, "A", 'binary';
    is " 65 ".chrs, "A", 'spaces around';
    is ("65", "0x42").chrs, "AB", 'in a list';
    is "\x[0666]\x[0665]".chrs, "A", 'digits of another script';
    throws-like { "65.5".chrs }, Exception, 'a Rat', message => /'cannot unbox to a native integer'/;
    throws-like { 65.0.chrs.sink }, X::TypeCheck, 'a Rat shows its fraction', message => /'(65.0)'/;
}

subtest 'integer operators refuse a number over zero' => {
    plan 8;
    throws-like { sink (1/0) +& 3 }, X::Numeric::DivideByZero, '+&';
    throws-like { sink "1/0" +| 3 }, X::Numeric::DivideByZero, '+|';
    throws-like { sink "0/0" +< 7 }, X::Numeric::DivideByZero, '+<';
    throws-like { sink 3 gcd (1/0) }, X::Numeric::DivideByZero, 'gcd';
    throws-like { sink "1/0" lcm 3 }, X::Numeric::DivideByZero, 'lcm';
    throws-like { sink (1/0) % 2 }, X::Numeric::DivideByZero, '%';
    throws-like { sink "1/0" % 2 }, X::Numeric::DivideByZero, '% of a text';
    throws-like { sink "1/0" %% 2 }, X::Numeric::DivideByZero, '%%';
}

subtest 'the parts of a version' => {
    plan 10;
    is-deeply Version.new("1__0").parts.List, (1, "__", 0), 'underscores are letters';
    is-deeply Version.new("a__b").parts.List, ("a__b",), 'within a word too';
    is (v1_a_2).Str, "1._a_.2", 'in a literal';
    is-deeply Version.new("1\x[FF12]").parts.List, (12,), 'digits of another script';
    is Version.new("1\x[FF12]").Str, "1\x[FF12]", 'keep their spelling';
    is Version.new("\x[2167]1").raku, "v1", 'a Roman numeral separates';
    is-deeply Version.new("+").parts.List, (), 'no part at all';
    is Version.new("+").Str, "", 'and no text';
    is Version.new("-").raku, "Version.new", 'like the empty version';
    is Version.new("1+").Str, "1+", 'a plus after a part stays';
}

subtest 'sprintf' => {
    plan 4;
    throws-like { sprintf("%a", "abc") }, X::Str::Sprintf::Directives::BadType, '%a of no number';
    throws-like { sprintf("%A", "abc") }, X::Str::Sprintf::Directives::BadType, '%A of no number',
        directive => "a";
    is sprintf("%a", "1.5"), sprintf("%a", 1.5), '%a of a number';
    throws-like { sprintf("% .1n", 5) }, X::Str::Sprintf::Directives::Unsupported,
        'the message has one space', message => /^'Directive .1n is not valid'/;
}

subtest 'fmt with a separator is for lists' => {
    plan 6;
    throws-like { Nil.fmt("%d", ",") }, X::Multi::NoMatch, 'Nil', message => /'fmt(Nil:U: Str:D, Str:D)'/;
    throws-like { Int.fmt("%s", ",") }, X::Multi::NoMatch, 'Int', message => /'fmt(Int:U: Str:D, Str:D)'/;
    throws-like { 5.fmt("%s", ",") }, X::Multi::NoMatch, 'an Int';
    is [1, 2].fmt("%s", "-"), "1-2", 'an Array';
    is (1..3).fmt("%s", "-"), "1-2-3", 'a Range';
    is (quietly Nil.fmt("%d")), "0", 'Nil without one';
}

subtest 'digits of an Int' => {
    plan 3;
    is 5.base(3, 2), "12.00", 'pad it';
    throws-like { 5.base(3, "2") }, X::Multi::NoMatch, 'but no text does';
    throws-like { 5.base(99, "2") }, X::Multi::NoMatch, 'whatever the radix';
}
