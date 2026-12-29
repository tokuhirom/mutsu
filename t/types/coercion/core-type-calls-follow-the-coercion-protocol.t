use Test;

# Calling a core type, and declaring a coercion to it, go through the same
# coercion protocol: the value's own method, then the type's `new`.

plan 13;

subtest 'a value no Date can be made of is refused' => {
    plan 12;
    for Less, True, 5, 3+4i, (1, 2), set(1, 2), v1.2, Duration.new(5) -> \value {
        throws-like { Date(value) }, X::Coerce::Impossible, value.raku;
    }
    is Date("2024-01-02"), Date.new(2024, 1, 2), 'text';
    is Date(DateTime.new(2024, 1, 2, 3, 4, 5)), Date.new(2024, 1, 2), 'a DateTime';
    throws-like { Date("x") }, X::Temporal::InvalidFormat, 'no date';
    throws-like { DateTime((1, 2)) }, X::Coerce::Impossible, 'no DateTime of a list';
}

subtest 'DateTime takes any real number' => {
    plan 6;
    is DateTime(True).posix, 1, 'a Bool';
    is DateTime(Less).posix, -1, 'an enum';
    is DateTime.new(3+0i).posix, 3, 'a Complex without an imaginary part';
    is DateTime.new(Duration.new(5)).posix, 5, 'a Duration';
    is (my DateTime() $ = True).posix, 1, 'in a declaration';
    throws-like { DateTime.new(3+4i) }, X::Numeric::Real, 'a Complex with one';
}

subtest 'Uni' => {
    plan 8;
    is-deeply Uni(65).list, (65,), 'a number';
    is-deeply Uni((65, 66)).list, (65, 66), 'a list';
    is-deeply Uni(65..67).list, (65, 66, 67), 'a range';
    is-deeply (my Uni() $ = 65).list, (65,), 'in a declaration';
    is-deeply (sub (Uni() $u) { $u })([65, 66]).list, (65, 66), 'in a parameter';
    throws-like { Uni("5") }, Exception, message => /'cannot unbox to a native integer: P6opaque, Str'/, 'text';
    throws-like { Uni.new(1.5) }, Exception, message => /'P6opaque, Rat'/, 'a Rat';
    throws-like { Uni.new(Date.today) }, Exception, message => /'P6opaque, Date'/, 'an object';
}

subtest 'Duration' => {
    plan 9;
    is (my Duration() $ = 5).tai, 5, 'in a declaration';
    is (sub (Duration() $d) { $d })("1.5").tai, 1.5, 'text in a parameter';
    is Duration((1, 2)).tai, 2, 'a list';
    is Duration(bag <a a>).tai, 2, 'a bag';
    is Duration.new(Date.new(2024, 1, 2)).tai, 60311, 'a Date';
    is Duration.new("").tai, 0, 'empty text';
    throws-like { Duration("abc") }, X::Str::Numeric, 'other text';
    throws-like { Duration.new(1/0).tai + 0 }, X::Numeric::DivideByZero, 'a Rat without a value';
    throws-like { Duration.new({ 5 }) }, X::Multi::NoMatch, 'a block';
}

subtest 'a set with an element type' => {
    plan 5;
    is-deeply Set[Int](5), Set[Int].new(5), 'called';
    is-deeply (my Set[Int]() $ = (5, 5)), Set[Int].new(5), 'in a declaration';
    is-deeply Bag[Str](<a a>)<a>, 2, 'a bag';
    throws-like { Set[Int](1.5) }, X::TypeCheck::Binding, 'an element of another type';
    throws-like { my Set[Int]() $x = "a" }, X::TypeCheck::Binding, 'and in a declaration';
}

subtest 'Order' => {
    plan 7;
    is-deeply (my Order() $ = 5), More, 'the sign of a number';
    is-deeply (my Order() $ = "-3"), Less, 'the sign of text';
    is-deeply (my Order() $ = ()), Same, 'the sign of a list';
    throws-like { my Order() $x = "abc" }, X::Str::Numeric, 'text that is no number';
    throws-like { my Order() $x = v1.2 }, X::Enum::NoValue, 'an object';
    throws-like { Order((1, 2)).sink }, X::Enum::NoValue, 'a call looks the value up';
    is-deeply Order(1), More, 'which it finds';
}

subtest 'a value without the method' => {
    plan 9;
    my \pair = 'a' => 1;
    for &Rat-of, &FatRat-of, &Complex-of, &Real-of, &Numeric-of, &IO-of, &Path-of -> &make {
        throws-like { make(pair) }, X::Coerce::Impossible, &make.name;
    }
    sub Rat-of(\v) { Rat(v) }
    sub FatRat-of(\v) { FatRat(v) }
    sub Complex-of(\v) { Complex(v) }
    sub Real-of(\v) { Real(v) }
    sub Numeric-of(\v) { Numeric(v) }
    sub IO-of(\v) { IO(v) }
    sub Path-of(\v) { my IO::Path() $p = v }
    throws-like { IO::Path.new(set(1)) }, X::Multi::NoMatch, 'no path is made of a set';
    throws-like { IO::Path.new(1/0) }, X::Numeric::DivideByZero, 'nor of 1/0';
}

subtest 'types without a constructor' => {
    plan 4;
    throws-like { Instant(5) }, X::Cannot::New, 'Instant';
    throws-like { my Instant() $x = 5 }, X::Cannot::New, 'in a declaration';
    throws-like { my Promise() $x = 5 }, X::Coerce::Impossible, 'Promise';
    isa-ok Instant(DateTime.new(2024, 1, 2, 3, 4, 5)), Instant, 'the method of a DateTime';
}

subtest 'coercion types' => {
    plan 7;
    is Set(Int).^name, 'Set(Int)', 'Set';
    is SetHash(Int).^name, 'SetHash(Int)', 'SetHash';
    is Bag(Any).^name, 'Bag(Any)', 'Bag';
    is BagHash(Any).^name, 'BagHash(Any)', 'BagHash';
    is Mix(Str).^name, 'Mix(Str)', 'Mix';
    is MixHash(Str).^name, 'MixHash(Str)', 'MixHash';
    is Slip(Int).^name, 'Slip(Int)', 'Slip';
}

subtest 'collections' => {
    plan 13;
    my \bytes = buf8.new(65, 66);
    is-deeply (my List() $ = bytes), (65, 66), 'List() of a buffer';
    is-deeply (my Array() $ = bytes), [65, 66], 'Array() of a buffer';
    is Slip(bytes).elems, 2, 'Slip of a buffer';
    is Slip(bag(<a a>)).elems, 1, 'Slip of a bag';
    is-deeply Set(1..3), set(1, 2, 3), 'Set of a range';
    is-deeply Bag(bytes), bag(65, 66), 'Bag of a buffer';
    is (my List() $ = 1..*)[3], 4, 'List() of an endless range';
    is-deeply Hash(set(1)).keys.head, 1, 'the keys of a set stay as they are';
    is-deeply Hash(\(1, :a)), { :a }, 'the named part of a Capture';
    throws-like { my Hash() $x = Less }, X::Hash::Store::OddNumber, 'Hash() of an enum';
    throws-like { my Hash() $x = <5> }, X::Hash::Store::OddNumber, 'Hash() of an allomorph';
    throws-like { my Hash() $x = { 5 } }, Exception, message => /'store in a Hash'/, 'Hash() of a block';
    throws-like { Map({ 5 }) }, Exception, message => /'store in a Map'/, 'Map of a block';
}

subtest 'text' => {
    plan 3;
    isa-ok Str(<5>), IntStr, 'an allomorph is a Str';
    throws-like { my Str() $x = 1/0 }, X::Numeric::DivideByZero, '1/0 has no text';
    is (quietly my Str() $ = /a/), '', 'a regex has none either';
}

subtest 'what a coercion throws' => {
    plan 5;
    my sub to-int(Int() $x) { $x }
    my sub to-path(IO() $x) { $x }
    throws-like { to-int(1..*) }, X::Numeric::CannotConvert, 'an endless range';
    throws-like { to-path("") }, X::AdHoc, message => /'non-empty string'/, 'an empty path';
    throws-like { (1..*).Int }, X::Numeric::CannotConvert, 'the method alone';
    throws-like { my Version() $x = Less; my Date() $y = Less }, X::Coerce::Impossible,
        message => /"from 'Order'"/, 'the type of an enum is named';
    throws-like { my UInt() $x = Less }, X::Coerce::Impossible,
        message => /"from 'Order' into 'UInt'"/, 'also by a subset';
}

subtest 'the usage message of MAIN' => {
    plan 5;
    sub usage($program) {
        my $proc = run $*EXECUTABLE, '-e', $program, '--help', :out, :err;
        my $text = $proc.out.slurp(:close);
        $proc.err.slurp(:close);
        $text
    }
    like usage('sub MAIN(**@a) { }'), /'[<a> ...]'/, '**@a takes arguments';
    like usage('sub MAIN(+a) { }'), /'[<a> ...]'/, 'so does +a';
    like usage('sub MAIN(*%h) { say "ran" }'), /ran|Usage/, '*%h';
    like usage('sub MAIN(Str :$f where *.chars > 1) { }'), /'-f[=Str where'/, 'a clause that accepts True';
    like usage('sub MAIN(Str :$f where { $_ eq "a" }) { }'), /'-f=<Str where'/, 'one that does not';
}
