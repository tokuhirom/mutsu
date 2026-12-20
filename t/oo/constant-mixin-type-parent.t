use Test;

# #22942: a constant bound to a mixin type object is a valid `is` parent:
# the class inherits from the mixin class (`Foo+{R}`) the type object
# constructs.

plan 6;

role R { method hi { "hi from R" } }
class Foo { method base { 'base' } }
constant T = Foo.^mixin(R);
class Sub is T { }

is Sub.^mro.map(*.^name).join(' '), 'Sub Foo+{R} Foo Any Mu', 'the mixin class is in the MRO';
is Sub.new.hi, 'hi from R', 'the role\'s method is inherited';
is Sub.new.base, 'base', 'so is the base class\'s';
ok Sub.new ~~ R, 'an instance does the role';

{
    my constant L = Foo.^mixin(R);
    my class Inner is L { method own { 'own' } }
    is Inner.new.hi, 'hi from R', 'a lexical constant works too';
    is Inner.new.own, 'own', 'next to the class\'s own methods';
}
