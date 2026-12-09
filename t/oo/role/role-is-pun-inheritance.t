use Test;

# `class C is R` with a plain role R puns R and inherits from the pun (#20633):
# the pun and C each own their attributes, so redeclaring one is no duplicate.

plan 16;

{
    role R { has Str $.user; method u { $!user } }
    class C is R { has Str $.user = 'child' }
    my $c = C.new;
    is $c.user, 'child', 'the class attribute shadows the pun attribute of the same name';
    is $c.u.raku, 'Str', "the role's method reads the pun's own slot";
    ok C.new ~~ R, 'the class still does the role';
    is C.^parents.map(*.^name).join(','), 'R', '.^parents names the punned role';
    is C.^mro.map(*.^name).join(','), 'C,R,Any,Mu', '.^mro walks through the pun';
    is C.^roles.map(*.^name).join(','), 'R', '.^roles includes the pun\'s role';
}

{
    role R2 { has Str $.user; method u { $!user } }
    class D is R2 { }
    is D.new(user => 'x').u, 'x', 'a pun attribute is set through the constructor';
    nok D.^parents[0] === R2, 'the parent is the pun class, not the role';
}

{
    role R1 { method foo { 'R1::foo' } }
    class Foo is R1 { method foo { 'Foo::foo » ' ~ callsame } }
    class Bar is Foo { }
    is Foo.new.foo, 'Foo::foo » R1::foo', 'callsame reaches the pun method';
    is Bar.new.foo, 'Foo::foo » R1::foo', 'callsame reaches the pun method from a child';
    is Foo.new.R1::foo, 'R1::foo', 'a role-qualified call reaches the pun method';
}

{
    role Resource { has Str $.type }
    role ExtResource does Resource { has Str $.path; method render { "{self.type}:{self.path}" } }
    class TextureResource is ExtResource { has Str $.type = 'Texture' }
    is TextureResource.new(path => 'a.png').render, 'Texture:a.png',
        'a pun of a role that does another role is inheritable (Godot::Fun shape)';
}

{
    my class C1 { }
    my class C2 is C1 { }
    my role R3b is C2 { }
    my role R3a does R3b { }
    my class C3 hides R3a { }
    is C3.^mro_unhidden.map(*.^name).join(','), 'C3,C2,C1,Any,Mu', '`hides` on a role hides the pun';
    my role R4 is hidden { method m { 'R4' } }
    my class C4 is R4 { method m { 'C4>' ~ callsame } }
    is C4.^mro_unhidden.map(*.^name).join(','), 'C4,Any,Mu', 'a hidden role hides its pun';
}

{
    role P[::T] { method t { T } }
    class PC is P[Int] { }
    is PC.new.t.^name, 'Int', 'a parameterized `is R[...]` still works';
    my role LR { method lm { 'lm' } }
    my class LC is LR { }
    is LC.new.lm, 'lm', 'a lexical role puns too';
}
