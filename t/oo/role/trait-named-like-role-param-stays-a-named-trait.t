use Test;

# XML::Class: a parametric role's `Str :$xe` parameter binds a type object under
# the bare key `xe`; an attribute trait `is xe` in an unrelated class must still
# dispatch as a named trait rather than as a positional type.
plan 4;

multi sub trait_mod:<is>(Attribute $a, Bool :$xe!) { $a.^name; }
multi sub trait_mod:<is>(Attribute $a, Str:D :$xe!) { $a.^name; }
role R[Str :$xe] {
    # A role body's own trait is not visible outside the role (#24148).
    multi sub trait_mod:<is>(Attribute $a, Bool :$inner!) is export { $a.^name; }
}
class Pre does R { has Int $.y; }

lives-ok { EVAL 'class I0 { has Int $.x is xe; }' }, "bare trait after composing the role";
lives-ok { EVAL 'class I1 { has Int $.x is xe("a"); }' }, "trait with an argument";
dies-ok { EVAL 'class I2 { has Int $.x is inner; }' }, "the role body's own trait outside the role";
ok Pre.new(y => 1).y == 1, "composed class still works";
