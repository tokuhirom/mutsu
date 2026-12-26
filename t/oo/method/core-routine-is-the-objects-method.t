use v6;
use Test;

# `chars($x)`, `defined($x)` and the like are `$x.chars`, `$x.defined`: an
# object answers with its own method.

plan 20;

class C {
    method chars { 9 }
    method chr { 'c' }
    method defined { False }
    method elems { 4 }
    method end { 7 }
    method sum { 8 }
    method uniname { 'NAME' }
    method split($d) { "S$d" }
}
my $c = C.new;
is chars($c), 9, 'chars';
is chr($c), 'c', 'chr';
is defined($c), False, 'defined';
is ($c,).map(&defined), (False,), '&defined';
is elems($c), 4, 'elems';
is end($c), 7, 'end';
is sum($c), 8, 'sum';
is uniname($c), 'NAME', 'uniname';
is split(',', $c), 'S,', 'split names the invocant last';
is defined(C), False, 'defined of the type object';

my $m = 65 but role { method chars { 9 }; method uc { 'UU' }; method defined { False } };
is chars($m), 9, 'chars of a mixin';
is uc($m), 'UU', 'uc of a mixin';
is defined($m), False, 'defined of a mixin';

is chars('ab' but role { method chars { 9 } }), 2, 'chars of a mixed-in Str is that of the Str';
class S is Str { method chars { 9 } }
is chars(S.new(value => 'abc')), 3, 'chars has a candidate for a Str';

class L is Array { method reverse { 45 }; method sort { 46 } }
is (reverse(L.new(1, 2)), sort(L.new(1, 2))), (45, 46), 'reverse and sort of an Array subclass';

class T is Cool { method Str { 'abc' } }
is (uc(T.new), chars(T.new), flip(T.new), substr(T.new, 1)), <ABC 3 cba bc>,
    'the text of a Cool object is its Str';

class N { }
throws-like { uc(N.new) }, X::Method::NotFound, 'an object that is no Cool has no uc';
throws-like { chars(N.new) }, X::Method::NotFound, 'and no chars';

class E { method defined { die 'x' } }
throws-like { defined(E.new) }, X::AdHoc, message => 'x', 'what defined throws is thrown';
