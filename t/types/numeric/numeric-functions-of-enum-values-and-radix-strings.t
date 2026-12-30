use Test;

# Numeric functions called on values of an enum and on strings in any notation,
# `clone` with a name the class has no attribute for, and two Unicode properties.
# Each expected text is what Rakudo prints.

plan 46;

is do { my enum E (a => 1, b => 2); (exp(b)).join(' ') }, '7.38905609893065',
    'my enum E (a => 1, b => 2): exp(b)';
is do { my enum E (a => 1, b => 2); (round(a)).join(' ') }, 'a',
    'my enum E (a => 1, b => 2): round(a)';
is do { my enum E (a => 1, b => 2); (truncate(b), floor(b), ceiling(b)).join(' ') }, 'b b b',
    'my enum E (a => 1, b => 2): truncate(b), floor(b), ceiling(b)';
is do { my enum E (a => 1, b => 2); (abs(b), sign(b)).join(' ') }, '2 1',
    'my enum E (a => 1, b => 2): abs(b), sign(b)';
is do { my enum E (a => 1, b => 2); (lsb(b), msb(b)).join(' ') }, '1 1',
    'my enum E (a => 1, b => 2): lsb(b), msb(b)';
is do { my enum E (a => 1, b => 2); (round("", b)).join(' ') }, '0',
    'my enum E (a => 1, b => 2): round("", b)';
is do { my enum E (a => 1, b => 2); (round(5, b), round(b, 5)).join(' ') }, '6 0',
    'my enum E (a => 1, b => 2): round(5, b), round(b, 5)';
is do { my enum E (a => 1, b => 2); (exp(b, 3), exp(3, b), log(8, b)).join(' ') }, '9 8 3',
    'my enum E (a => 1, b => 2): exp(b, 3), exp(3, b), log(8, b)';
is do { my enum E (a => 1, b => 2); (sqrt(b), log2(b), sin(b)).join(' ') }, '1.4142135623730951 1 0.9092974268256817',
    'my enum E (a => 1, b => 2): sqrt(b), log2(b), sin(b)';
is do { my enum E (a => 1, b => 2); (atan2(b, a), cis(b)).join(' ') }, '1.1071487177940904 -0.4161468365471424+0.9092974268256817i',
    'my enum E (a => 1, b => 2): atan2(b, a), cis(b)';
is do { my enum E (a => 1, b => 2); (is-prime(b), chr(b).ord, expmod(b, b, 3)).join(' ') }, 'True 2 1',
    'my enum E (a => 1, b => 2): is-prime(b), chr(b).ord, expmod(b, b, 3)';
is do { my enum E (a => 1, b => 2); (roots(4, b).elems).join(' ') }, '2',
    'my enum E (a => 1, b => 2): roots(4, b).elems';
is do { my enum E (a => 1.5); (round(a), floor(a), truncate(a), a.round).join(' ') }, '2 1 1 2',
    'my enum E (a => 1.5): round(a), floor(a), truncate(a), a.round';
is do { (acosh("0x1F")).join(' ') }, '4.1268741377911216',
    'acosh("0x1F")';
is do { (cosech("0x2")).join(' ') }, '0.2757205647717832',
    'cosech("0x2")';
is do { (atan2("0x1F", 2)).join(' ') }, '1.5063694873693432',
    'atan2("0x1F", 2)';
is do { (atan2(2, "0x1F")).join(' ') }, '0.06442683942555355',
    'atan2(2, "0x1F")';
is do { (log(8, "0x2")).join(' ') }, '3',
    'log(8, "0x2")';
is do { (log("0x8", "0x2")).join(' ') }, '3',
    'log("0x8", "0x2")';
is do { ("0x1F" ≅ 0e0, "0x1F" =~= 31, "0b11" ≅ 3e0).join(' ') }, 'False True True',
    '"0x1F" ≅ 0e0, "0x1F" =~= 31, "0b11" ≅ 3e0';
is do { (asinh("0x2"), sech("0x2"), asec("0x2"), acosec("0x2")).join(' ') }, '1.4436354751788103 0.2658022288340797 1.0471975511965979 0.5235987755982989',
    'asinh("0x2"), sech("0x2"), asec("0x2"), acosec("0x2")';
is do { (acosh("1/1"), atan2("1/2", "1/3")).join(' ') }, '0 0.982793723247329',
    'acosh("1/1"), atan2("1/2", "1/3")';
is do { (acosh("1+0i")).join(' ') }, '0+0i',
    'acosh("1+0i")';
is do { (roots("0x4", 2).elems).join(' ') }, '2',
    'roots("0x4", 2).elems';
is do { (roots(8, "3").elems).join(' ') }, '3',
    'roots(8, "3").elems';
is do { (round(-1-1i, True)).join(' ') }, '-1-1i',
    'round(-1-1i, True)';
is do { ((1.5+2.5i).round(True)).join(' ') }, '2+3i',
    '(1.5+2.5i).round(True)';
is do { (round(3.7, True)).join(' ') }, '4',
    'round(3.7, True)';
is do { (exp(2, 1+2i)).join(' ') }, '-3+4i',
    'exp(2, 1+2i)';
is do { (exp(1+2i, 0i)).join(' ') }, '0+0i',
    'exp(1+2i, 0i)';
is do { ("»".uniprop("bmg"), "(".uniprop("Bidi_Mirroring_Glyph"), "≤".uniprop("bmg")).join(' ') }, '« ) ≥',
    '"»".uniprop("bmg"), "(".uniprop("Bidi_Mirroring_Glyph"), "≤".uniprop("bmg")';
is do { ("a".uniprop("bmg")).join(' ') }, '',
    '"a".uniprop("bmg")';
is do { ("\x[378]".uniprop("Canonical_Combining_Class"), "a".uniprop("ccc"), "\x[301]".uniprop("ccc")).join(' ') }, 'Not_Reordered 0 230',
    '"\\x[378]".uniprop("Canonical_Combining_Class"), "a".uniprop("ccc"), "\\x[301]".uniprop("ccc")';
is do { my class A { has $.a }; my $x = A.new(:a(1)); ($x.clone(:zz) eqv $x).join(' ') }, 'True',
    '$x.clone(:zz) eqv $x';
is do { my class A { has $.a }; my $x = A.new(:a(1)); ($x.clone(:a(3), :zz).a).join(' ') }, '3',
    '$x.clone(:a(3), :zz).a';
is do { my role R { has $.r }; my class A does R { has $.a }; my $x = A.new(:a(1), :r(2)); ($x.clone(:r(3)).r, $x.clone(:zz) eqv $x).join(' ') }, '3 True',
    '$x.clone(:r(3)).r, $x.clone(:zz) eqv $x';
is do { my class P { has $.a }; my class A is P { has $.b }; my $x = A.new(:a(1), :b(2)); ($x.clone(:b(6), :c(3)) eqv A.new(:a(1), :b(6))).join(' ') }, 'True',
    '$x.clone(:b(6), :c(3)) eqv A.new(:a(1), :b(6))';
is do { my class X1 is Exception { has $.m; method message { "m$!m" } }; (X1.new(:m(1)).clone(:m(2)).message).join(' ') }, 'm2',
    'X1.new(:m(1)).clone(:m(2)).message';
throws-like { roots(1, NaN) }, X::Numeric::CannotConvert, 'roots(1, NaN) is refused';
throws-like { roots(8, Inf) }, X::Numeric::CannotConvert, 'roots(8, Inf) is refused';
throws-like { roots(2, 1+2i) }, X::Numeric::Real, 'roots(2, 1+2i) is refused';
throws-like { atan2(1, 2i) }, X::Method::NotFound, 'atan2(1, 2i) is refused';
throws-like { 1.atan2(2i) }, X::Method::NotFound, '1.atan2(2i) is refused';
throws-like { acosh("abc") }, X::Str::Numeric, 'acosh("abc") is refused';
throws-like { atan2(1, "abc") }, X::Str::Numeric, 'atan2(1, "abc") is refused';
throws-like { log(8, "abc") }, X::Str::Numeric, 'log(8, "abc") is refused';
