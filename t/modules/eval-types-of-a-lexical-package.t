use v6;
use Test;

# A type held by a lexical class or module around an `EVAL` is a type of the
# code it compiles (#24929).

plan 14;

{
    my class O { class I { class J { } }; role R { }; subset S of Int; enum E <a b> }
    is EVAL('my O::I $x; $x.^name'), 'O::I', 'the type of a scalar';
    is EVAL('my O::I @x; @x.of.^name'), 'O::I', '... of an array';
    is EVAL('my O::I %x; %x.of.^name'), 'O::I', '... of a hash';
    is EVAL('my O::I::J $x; $x.^name'), 'O::I::J', 'a class nested deeper';
    is EVAL('sub f(O::I $x) { $x.^name }; f(O::I)'), 'O::I', 'the type of a parameter';
    is EVAL('class Z { has O::I $.x }; Z.new.x.^name'), 'O::I', '... of an attribute';
    is EVAL('class K is O::I { }; K.^mro[1].^name'), 'O::I', 'a parent';
    ok EVAL('class L does O::R { }; L ~~ O::R'), 'a role';
    is EVAL('my O::S $x = 3; $x'), 3, 'a subset';
    is EVAL('my O::E $x; $x.^name'), 'E', 'an enum';
    throws-like 'my O::Nope $x', X::Comp::Group, 'a name the class does not hold';
}

{
    my module O { class I { method m { 'module' } } }
    is EVAL('my O::I $x .= new; $x.m'), 'module', 'a class of a lexical module';
}

sub twice {
    my class O { class I { } }
    EVAL 'my O::I $x; $x.^name'
}
twice;
is twice(), 'O::I', 'in a routine that runs again';

throws-like 'my O::I $x', X::Comp::Group, 'not outside the scope of the package';
