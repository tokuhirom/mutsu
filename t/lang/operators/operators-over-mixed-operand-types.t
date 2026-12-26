use Test;

# Built-in operators over operands of two different types answer as Rakudo does.

plan 11;

subtest 'unicmp and coll take two Cools or two Pairs' => {
    plan 8;
    is 5 unicmp "5", Same, 'a number and a string';
    is { a => 1 } unicmp "b", Less, 'a Hash is Cool';
    is (1, 2) coll "2", Less, 'a list is Cool';
    is (a => 1) unicmp (a => 1), Same, 'two Pairs';
    throws-like { set(1) unicmp "a" }, X::Multi::NoMatch, 'a Set';
    throws-like { v1.2 coll v1.2 }, X::Multi::NoMatch, 'a Version';
    throws-like { "a" unicmp Date.new(2024, 1, 1) }, X::Multi::NoMatch, 'a Date';
    throws-like { "a" coll Buf.new(1) }, X::Multi::NoMatch, 'a Buf';
}

subtest 'a Regex is false in a logical operator while $_ matches nothing' => {
    plan 5;
    is-deeply (/b/ ^^ 5), 5, '^^';
    is-deeply (/b/ ?& 5), False, '?&';
    is-deeply (/b/ ?^ 5), True, '?^';
    is-deeply (/b/ ?| 0), False, '?|';
    given "abc" {
        is-deeply (/b/ ?& 5), True, 'and true once it matches';
    }
}

subtest 'a class with a Bool of its own' => {
    plan 2;
    my class Off { method Bool { False } }
    is-deeply (Off.new ^^ 3), 3, '^^';
    is-deeply (Off.new ?| 0), False, '?|';
}

subtest 'string-bitwise operators over Blobs' => {
    plan 5;
    is-deeply Blob.new(3, 4) ~| Buf.new(1, 2, 8), Blob.new(3, 6, 8), 'the type of the left one';
    is-deeply buf16.new(300) ~^ buf16.new(1), buf16.new(301), 'elements, not bytes';
    is "ab".encode ~& "a", "a", 'an encoded one is its text beside a Str';
    throws-like { Buf.new(1) ~| "a" }, X::Buf::AsStr, 'any other has none';
    throws-like { [~&] "a", Blob.new(1) }, X::Buf::AsStr, 'nor in a reduction';
}

subtest 'a Capture is the list of its positionals to a set operator' => {
    plan 4;
    is-deeply \(1, :a) (|) 5, set(1, 5), '(|)';
    is-deeply \(1, :a) (-) 1, set(), '(-)';
    is-deeply \(1, :a) (+) 1, bag(1, 1), '(+)';
    ok \(1, :a) (<=) (1, 2), '(<=)';
}

subtest 'minmax' => {
    plan 3;
    is-deeply (5 minmax Buf.new(1, 2)), 1..5, 'a Buf is the list of its numbers';
    is (Inf minmax { a => 1 }).raku, '{:a(1)}..Inf', 'a Hash is below Inf';
    is (Less minmax Less).raku, 'Order::Less..Order::Less', 'a value beside itself';
}

subtest 'items in the result of a hyper operator' => {
    plan 6;
    is ({ a => (1, 2) } »+» 1).raku, '{:a($(2, 3))}', 'the values of a Hash';
    is ({ a => { b => 1 } } »+« { a => { b => 2 } }).raku, '{:a(${:b(3)})}', 'of two Hashes';
    is ((1, 2) «+« [1, (2, 3)]).raku, '(2, $(4, 5))', 'a list in an Array beside a number';
    is ([1, (2, 3)] »+» 1).raku, '[2, (3, 4)]', 'not one on the left';
    is ((1, $(2, 3)) »+« (1, (2, 3))).raku, '(2, $(4, 6))', 'an item on the left stays one';
    throws-like { (1, 2) »=>« (1, 2, 3) }, X::HyperOp::NonDWIM,
        message => /'infix:«=>» are not'/, 'the operator in the message';
}

subtest 'mod' => {
    plan 8;
    my $d = Duration.new(2.5);
    is-deeply ($d mod "2"), Duration.new(0.5), 'a Duration stays one';
    is-deeply (5 mod $d), 0e0, 'and is a Num under a number';
    for 0, 0e0, NaN, Inf -> $divisor {
        throws-like { 7 mod $divisor }, X::Numeric::DivideByZero,
            message => /'7 by zero using div'/, "7 mod $divisor";
    }
    throws-like { $d mod 0 }, X::Numeric::DivideByZero,
        message => /'2.5 by zero using div'/, 'a Duration by zero';
    throws-like { $d % 0 }, X::Numeric::DivideByZero, 'under % too';
}

subtest 'integer operators' => {
    plan 5;
    is (Date.new(2024, 1, 1) gcd Int), 60310, 'a Date beside a type object';
    is (Buf.new(1, 2) +| Int), 2, 'a Buf beside one';
    throws-like { "x" x v1.2 }, X::Multi::NoMatch, 'a Version is no count';
    throws-like { sink NaN gcd 3 }, X::Numeric::CannotConvert, 'NaN is no Int';
    throws-like { sink 5 +& Inf }, X::Numeric::CannotConvert, 'nor is Inf';
}

subtest 'a meta operator refuses what the operator refuses' => {
    plan 5;
    throws-like { 2i R- v1.2 }, X::Multi::NoMatch, 'R- with a Version';
    throws-like { ((2i,) Z* (a => 1,)).eager }, X::Multi::NoMatch, 'Z* with a Pair';
    throws-like { sink 5 R- "x".IO }, X::Str::Numeric, 'R- with a path';
    throws-like { sink [+] Int, "abc" }, X::Str::Numeric, '[+] of a type object and text';
    is (True Zcmp "12").raku, (True cmp "12",).Seq.raku, 'Zcmp orders as cmp';
}

subtest 'cmp of values without a common candidate compares strings' => {
    plan 4;
    is (True cmp "12"), More, 'a Bool and a string';
    is (5 cmp (3, 1)), More, 'a number and a list';
    is ("x".IO cmp "a"), More, 'a path';
    is ((1 => True,) cmp set(1)), Same, 'a Set is its pairs beside a list';
}
