use v6;
use Test;

# A parameterized type constraint (`--> R[Int]`, NativeCall's
# `--> CArray[Str]`) checked against an instance is remembered per
# (class, type) like a nominal one (#21074). The type half of the memo key
# spells each name as the type it means in the running scope, so a short
# name imported or captured differently in another scope never reuses an
# answer it does not share.

plan 12;

role R[::T] { }
class C does R[Int] { }
class D does R[Str] { }

sub ret-int($x --> R[Int]) { $x }

is (^3).map({ ret-int(C.new).^name }).join(','), 'C,C,C',
    'a matching instance passes a parameterized return type every call';
for ^2 -> $i {
    throws-like { ret-int(D.new) }, X::TypeCheck::Return,
        "a non-matching instance fails it every call ($i)";
}

sub param-int(R[Int] $x) { $x.^name }
is param-int(C.new), 'C', 'a parameterized parameter type accepts a matching instance';
throws-like { param-int(D.new) }, X::TypeCheck::Binding,
    'and rejects a non-matching one after the memo holds an answer';

# A type capture means a different type on each call.
sub captured(::T $t, $x) { my R[T] $y = $x; $y.^name }
is captured(Int, C.new), 'C', 'a captured type argument (Int) accepts C';
throws-like { captured(Str, C.new) }, X::TypeCheck::Assignment,
    'the same spelling with the capture bound to Str rejects C';
is captured(Str, D.new), 'D', 'and accepts D';

# A short name bound by an import to a qualified type.
module Outer {
    our role Box[::T] is export { }
}
import Outer;
class IntBox does Box[Int] { }
sub ret-box($x --> Box[Int]) { $x }
is ret-box(IntBox.new).^name, 'IntBox', 'an imported short name in the type keys by its type';
is ret-box(IntBox.new).^name, 'IntBox', 'and keeps matching';
throws-like { ret-box(C.new) }, X::TypeCheck::Return,
    'a class not doing the imported role is rejected';

# Two argument types.
role Pair2[::A, ::B] { }
class P does Pair2[Int, Str] { }
sub ret-pair($x --> Pair2[Int, Str]) { $x }
is (^2).map({ ret-pair(P.new).^name }).join(','), 'P,P',
    'a two-argument parameterization is checked per call';
