use Test;
use NativeCall;

# #22932: a mixin type object (`C.^mixin(R)`, NativeCall's `CArray[num64]`)
# answered `.elems` from the built-in row ahead of the `:D` method its class
# declares, and the invocant error named the declaring class instead of the
# invocant's own type.

plan 7;

role R { }
class C2 {
    method elems(::?CLASS:D:) { 5 }
    method foo(::?CLASS:D:) { 6 }
    method bar(::?CLASS:U:) { 7 }
}
class D is C2 { }

throws-like { C2.^mixin(R).elems }, X::Parameter::InvalidConcreteness,
    message => /"type object of type" \s+ "'C2+\{R\}'"/,
    'a mixin type object runs its class\'s own .elems';
throws-like { C2.^mixin(R).foo }, X::Parameter::InvalidConcreteness,
    message => /"type object of type" \s+ "'C2+\{R\}'"/,
    'the invocant error names the mixin type';
throws-like { D.foo }, X::Parameter::InvalidConcreteness,
    message => /"type object of type" \s+ "'D'"/, 'and a subclass by its own name';
throws-like { D.new.bar }, X::Parameter::InvalidConcreteness,
    message => /"object instance of type" \s+ "'D'"/, 'an instance too';
is C2.^mixin(R).new.elems, 5, 'an instance of the mixin type runs it';

throws-like { CArray[num64].elems }, X::Parameter::InvalidConcreteness,
    message => /"type object of type" \s+ "'NativeCall::Types::CArray[num64]'"/,
    'CArray[num64].elems dies like rakudo';
is CArray[num64].new(1e0, 2e0).elems, 2, 'a CArray instance still counts';
