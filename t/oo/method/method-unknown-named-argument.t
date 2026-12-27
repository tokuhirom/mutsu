use v6;
use Test;

# A named argument that a core method does not know goes to its `*%_` and
# changes nothing; functions of a Complex on their branch cuts (#25154).

plan 8;

subtest 'renderers of an object' => {
    plan 11;
    class E { has $.a = 1 }
    is E.new.raku(:z), 'E.new(a => 1)', 'raku';
    is E.new.gist(:z), 'E.new(a => 1)', 'gist';
    is E.raku(:z), 'E', 'raku of a type object';
    is X::AdHoc.new(payload => 'p').Str(:z), 'p', 'Str of an exception';
    is X::AdHoc.new(payload => 'p').gist(:z), 'p', 'gist of an exception';
    is X::AdHoc.new(payload => 'p').raku(:z), 'X::AdHoc.new(payload => "p")', 'raku of an exception';
    class X::Own is Exception { has $.x = 1; method message { "m$!x" } }
    is X::Own.new.Str(:z), 'm1', 'Str of an own exception';
    is X::Own.new.raku(:z), 'X::Own.new(x => 1)', 'raku of an own exception';
    class Reads { method gist(:$z) { "z=$z" }; method raku(*%n) { %n.keys.join } }
    is Reads.new.gist(:z(3)), 'z=3', 'an own method gets its named argument';
    is Reads.new.raku(:z(3)), 'z', 'and so does a slurpy one';
    class Falls { method FALLBACK($name, *%n) { "$name %n<z>" } }
    is Falls.new.files(:z(4)), 'files 4', 'and a FALLBACK';
}

subtest 'enums, allomorphs and buffers' => {
    plan 11;
    is-deeply Less.ceiling(:z), Less, 'ceiling of an enum value';
    is-deeply Less.round(:z), Less, 'round of an enum value';
    is-deeply <42>.ceiling(:z), <42>, 'ceiling of an IntStr';
    is-deeply <42>.combinations(:z).List, ((), (<42>,)), 'combinations of an IntStr';
    is-deeply Blob.new(1, 2, 3).reverse(:z), Blob.new(3, 2, 1), 'Blob.reverse';
    my $buf = Buf.new(200, 1);
    is-deeply $buf.splice(:z), Buf.new(200, 1), 'Buf.splice';
    is $buf.elems, 0, 'which empties it';
    is-deeply Num.new(:z), 0e0, 'Num.new';
    is Slip.new(1, 2, :z).elems, 2, 'Slip.new';
    is-deeply Buf.new(1, 2).subbuf(1, :z), Buf.new(2), 'Buf.subbuf';
    is (1, 2, 3).rotor(2, :partial, :z).elems, 2, 'a known name is still read';
}

subtest 'an enum type and values' => {
    plan 3;
    ok Order.isa(0), 'a value asks for its type';
    nok Order.isa(1.5), 'another type';
    ok Order.isa(Int), 'the type itself';
}

subtest 'arcus functions on the branch cut' => {
    plan 6;
    is-approx (4i).atan.re, π / 2, 'atan above i';
    is-approx (4i).atan.im, 0.2554128, :abs-tol(1e-6), 'and its imaginary part';
    is-approx (-4i).atan.re, π / 2, 'atan below -i';
    is-approx (0.5i).acotan.re, π / 2, 'acotan inside';
    is-approx (2 + 2i).atan.re, 1.3112233, :abs-tol(1e-6), 'atan elsewhere';
    is Complex.new(0e0, 1e0).atan.im, Inf, 'atan of i';
}

subtest 'the sign of a zero' => {
    plan 4;
    is Complex.new(1e0, 0e0).sinh.im.raku, '-0e0', 'sinh';
    is Complex.new(1e0, 0e0).cosh.im.raku, '-0e0', 'cosh';
    is Complex.new(1e0, 0e0).tanh.im.raku, '-0e0', 'tanh';
    is Complex.new(0e0, 2e0).sinh.re.raku, '0e0', 'sinh of an imaginary number';
}

subtest 'inverse hyperbolic functions' => {
    plan 4;
    is (-1).acosech, -(1.acosech), 'acosech is odd';
    ok Complex.new(0e0, 0e0).asech.isNaN, 'asech of a Complex zero';
    ok Complex.new(0e0, 0e0).acotanh.isNaN, 'acotanh of a Complex zero';
    throws-like { 0.acosech.Str }, X::Numeric::DivideByZero, 'acosech of 0';
}

subtest 'powers of a Complex zero' => {
    plan 3;
    ok ((0 + 0i) ** -1).isNaN, 'a negative one';
    is (0 + 0i) ** 2, 0 + 0i, 'a positive one';
    is (0 + 0i) ** 0, 1 + 0i, 'the zeroth';
}

subtest 'metamethods read their named arguments' => {
    plan 3;
    is Array.^mro(:roles).map(*.^name), 'Array List Positional Iterable Cool Any Mu', '^mro(:roles)';
    is Array.^parents(:all).map(*.^name), 'List Cool Any Mu', '^parents(:all)';
    is [1].^mro(:roles).map(*.^name), 'Array List Positional Iterable Cool Any Mu', 'of an instance';
}
