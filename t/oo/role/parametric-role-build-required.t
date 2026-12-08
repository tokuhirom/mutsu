use Test;

# A `submethod BUILD` that a parametric role composes in may set an
# `is required` attribute: the check runs after BUILD (#20484).

plan 4;

role R[::T] {
    has $.t is required;
    submethod BUILD() { $!t := T.new }
}
class K does R[Int] { }
is K.new.t, 0, 'a class that does a parametric role';
is R[Str].new.t, '', 'the pun of a parametric role';

role Unset[::T] {
    has $.t is required;
    submethod BUILD() { }
}
class U does Unset[Int] { }
throws-like { U.new }, X::Attribute::Required, 'a BUILD that leaves it unset still dies';

role Tc { }
class Tc::Std { }
role Typed[::T] {
    has Tc::Std:D $.t is required;
    submethod BUILD() { $!t := T.new }
}
is Typed[Tc::Std].new.t.^name, 'Tc::Std', 'Trait::Traced\'s Tracer::Memory shape';
