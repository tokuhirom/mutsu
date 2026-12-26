use v6;
use Test;

# Methods without arguments on built-in values, compared with rakudo (#24368).

plan 12;

subtest 'a Uni lists its codepoints', {
    plan 8;
    my $uni = "aé".NFD;
    is-deeply $uni.eager, (97, 101, 769), 'eager';
    is-deeply $uni.Seq.List, (97, 101, 769), 'Seq';
    is-deeply $uni.Slip.List, (97, 101, 769), 'Slip';
    is-deeply $uni.Array, [97, 101, 769], 'Array';
    is-deeply $uni.reverse.List, (769, 101, 97), 'reverse';
    is-deeply $uni.squish.List, (97, 101, 769), 'squish';
    is $uni.end, 2, 'end';
    is-deeply ($uni.min, $uni.max), (97, 769), 'min and max';
}

subtest 'a Capture is its positional arguments', {
    plan 3;
    is \(1, 2, :a).end, 1, 'end';
    is-deeply \(1, 2, :a).are, Int, 'are';
    is \().end, -1, 'end of an empty one';
}

subtest 'a Stash is a Hash', {
    plan 9;
    package Full { our $x = 1; our $y = 2 }
    package Empty { }
    is-deeply Full.WHO.sort>>.key, ('$x', '$y'), 'sort';
    is Full.WHO.Set.elems, 2, 'Set';
    is Full.WHO.end, 1, 'end';
    is Full.WHO.max.key, '$y', 'max';
    is Full.WHO.sqrt, 2.sqrt, 'a method of its number';
    is-deeply Full.WHO.Bool, True, 'Bool with symbols';
    is-deeply Empty.WHO.Bool, False, 'Bool without';
    is (Empty.WHO ?? 'yes' !! 'no'), 'no', 'as a condition';
    is-deeply Empty.WHO.List, (), 'List';
}

subtest 'Nil is a list of one item', {
    plan 9;
    is-deeply Nil.eager, (Nil,), 'eager';
    is-deeply Nil.unique.List, (Nil,), 'unique';
    is-deeply Nil.squish.List, (Nil,), 'squish';
    is Nil.repeated.elems, 0, 'repeated';
    is Nil.end, 0, 'end';
    is-deeply Nil.Array, [Any], 'Array';
    isa-ok Nil.any, Junction, 'any';
    is Nil.combinations.elems, 2, 'combinations';
    is Nil.skip.elems, 0, 'skip';
}

subtest 'an endless range is not walked', {
    plan 8;
    ok (1..*).values.is-lazy, 'values';
    ok (1..*).cache.is-lazy, 'cache';
    ok (1..*).tree.is-lazy, 'tree';
    is-deeply (1..*).values[^3], (1, 2, 3), 'the first values';
    isa-ok (1..*).flat, Seq, 'flat is a Seq';
    is-deeply (5..*).flat.head(2).List, (5, 6), 'its first values';
    throws-like { (1..*).are }, X::Cannot::Lazy, message => 'Cannot infer type on a lazy list';
    throws-like { (1..*).collate.elems }, X::Cannot::Lazy, 'collate';
}

subtest 'a range with a fractional end is reversed from that end', {
    plan 5;
    is-deeply (1.5..4).reverse.List, (4, 3, 2), 'the lower end';
    is-deeply (1..4.5).reverse.List, (4.5, 3.5, 2.5, 1.5), 'the upper end';
    is-deeply (1^..^4.5).reverse.List, (3.5, 2.5, 1.5), 'both ends excluded';
    is-deeply (1e0..3e0).reverse.List, (3e0, 2e0, 1e0), 'whole Nums';
    is-deeply (1..^4).reverse.List, (3, 2, 1), 'Ints';
}

subtest 'conversions to a native integer', {
    plan 7;
    is 7.5.FatRat.int, 7, 'a FatRat';
    is 300.5.FatRat.int8, 44, 'a FatRat that wraps';
    is <3.7+0i>.int, 3, 'a Complex that is real';
    is ("a12" ~~ /\d+/).int, 12, 'a Match';
    throws-like { <1+2i>.int8 }, X::Numeric::Real, 'a Complex that is not';
    throws-like { NaN.chr }, X::Numeric::CannotConvert, 'chr of NaN';
    throws-like { Inf.chr }, X::Numeric::CannotConvert, 'chr of Inf';
}

subtest 'objects that are Cool', {
    plan 11;
    my class Table is Hash { }
    my $table = Table.new;
    $table<a> = 1;
    is-deeply $table.Int, 1, 'Int of an object derived from Hash';
    is $table.sqrt, 1, 'its sqrt';
    my $distance = StrDistance.new(before => "ab", after => "cd");
    is $distance.sqrt, 2.sqrt, 'StrDistance.sqrt';
    is $distance.is-prime, True, 'StrDistance.is-prime';
    is-deeply $distance.Real, 2, 'StrDistance.Real';
    is-deeply slip(1, 2).Int, 2, 'Slip.Int';
    is-deeply slip(1, 2).Rat, 2.0, 'Slip.Rat';
    is "a/1.2".IO.Version, 'a.1.2', 'IO::Path.Version';
    is Less.Version, 'Less', 'the Version of an enum value';
    is Endian::BigEndian.uniname, '<control-0002>', 'its uniname';
    is 1.Order, More, 'Int.Order';
}

subtest 'what every object has', {
    plan 7;
    is-deeply 5.is-generic, False, 'is-generic of a value';
    is-deeply Int.is-generic, False, 'is-generic of a type';
    is-deeply " \n".is-whitespace, True, 'is-whitespace';
    is-deeply "a ".is-whitespace, False, 'is-whitespace of letters';
    is $*KERNEL.serial, $*KERNEL, 'serial';
    my $signature = :(Int $x);
    ok $signature.serial === $signature, 'Signature.serial';
    is $signature.Supply.list.elems, 1, 'Signature.Supply';
}

subtest 'a call with too few arguments', {
    plan 3;
    for <can does set_why> -> $method {
        throws-like { 5."$method"() }, Exception,
            message => 'Too few positionals passed; expected 2 arguments but got 1', $method;
    }
}

subtest 'new on a value makes another of its class', {
    plan 4;
    is-deeply (1, 2).new(3, 4), (3, 4), 'List';
    is-deeply Map.new((a => 1)).new((b => 2)), Map.new((b => 2)), 'Map';
    is-deeply bag(1).new(2, 2), bag(2, 2), 'Bag';
    is-deeply set(1).new(2), set(2), 'Set';
}

subtest 'routines in a Set', {
    plan 2;
    sub f { }
    is set(&f).gist, 'Set(&f)', 'Set.gist';
    is bag(&f, &f).gist, 'Bag(&f(2))', 'Bag.gist';
}
