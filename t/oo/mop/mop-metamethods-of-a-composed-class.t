use v6;
use Test;

# What a metaobject lists, and when a change to a composed class takes effect
# (#24600). Checked against rakudo 2026.11.

plan 33;

sub names($type, |c) { $type.^methods(|c).map(*.name).join(' ') }

# --- .^methods: the order of the declarations -----------------------------
{
    my class C { has $.a; method m { }; submethod s { }; has $.b; method d { } }
    is names(C), 'm s d a b POPULATE', 'methods as declared, accessors, POPULATE';
    is names(C, :local), 'm s d a b POPULATE', '... and so with :local';
    is C.^methods.map(*.package.^name).head(5).join(' '), 'C C C C C', 'they are of the class';

    my class Heir is C { method z { }; method y { } }
    is names(Heir).words.head(9).join(' '), 'z y POPULATE m s d a b POPULATE',
        'the parent follows with its own list';
    is names(Heir).words.sort.join(' '), 'POPULATE POPULATE POPULATE a b d m s s y z',
        '... and with its submethods once more';
    is names(Heir, :local), 'z y POPULATE', ':local stops before it';
}

{
    my role R { method z { }; method y { }; has $.r }
    my class C does R { method b { }; method a { } }
    is names(R), 'z y', 'a role lists its methods as declared';
    is names(C), 'b a z y r POPULATE', 'a composing class lists them after its own';
    is names(C.new but role { method q { }; method p { } }, :local), 'q p',
        'the methods of a mixed-in role';
}

{
    my class C { my $.x; our $.y; method m { } }
    is names(C), 'x y m POPULATE', 'an accessor of the class itself comes with its declaration';
    my role R { my $.r; my $.s; my $.t; my $.u }
    is names(class :: does R { }), 'r s t u POPULATE', '... those of a role in their order';
    my class D { method m { }; method ^meta($) { 1 } }
    is names(D), 'm POPULATE', 'a ^method is the metaobject\'s';
    is D.^meta, 1, '... and callable';
    my class E { method b { }; has $.e handles <p q>; method a { } }
    is names(E), 'b a e p q POPULATE', 'handles comes with the accessor';
    my class F { method a { } }
    F.^add_method('later', my method later { });
    is names(F), 'a POPULATE later', 'a method added later is listed last';
    my enum N <n1 n2>;
    is names(N, :local).words.head(8).join(' '), 'new enums pair CALL-ME COERCE pred succ clone',
        'an enum has the order of its metaclass';
}

{
    my class C { submethod TWEAK { }; method a { } }
    is C.^submethod_table.keys.sort.join(' '), 'POPULATE TWEAK', '.^submethod_table';
    is C.^method_table.keys.join(' '), 'a', '.^method_table has no submethod';
    my $minted := Metamodel::ClassHOW.new_type(name => 'Minted');
    $minted.^add_method('m', my method m { 8 });
    $minted.^compose;
    is names($minted), 'm', 'a type made at run time has no POPULATE';
}

# --- changes to a composed class ------------------------------------------
{
    my role R { method r { 1 } }
    my class C { }
    C.^add_role(R);
    nok C ~~ R, 'a role added to a composed class is not done yet';
    is C.^roles.elems, 0, '... nor listed';
    dies-ok { C.new.r }, '... nor are its methods there';
    C.^compose;
    ok C ~~ R, '.^compose applies it';
    is C.new.r, 1, '... with its methods';

    my class P { }
    dies-ok { C.^add_parent(P) }, 'a composed class takes no parent';
    is C.^role_typecheck_list.^name, 'List', '.^role_typecheck_list is a List';
}

# --- exceptions -----------------------------------------------------------
is Exception.^attributes.map(*.name).join(' '), '$!ex $!bt', 'the attributes of Exception';
is X::AdHoc.^attributes.map(*.name).join(' '), '$!payload $!ex $!bt', '... are inherited';
is names(CX::Next, :local), 'message POPULATE', 'the methods of a control exception';

# --- Attribute.container --------------------------------------------------
{
    my class C { has Int $.x; has $.y is default(7); has @.z; has Str:D $.s = 'a' }
    my @a = C.^attributes;
    is @a.map(*.container.^name).join(' '), 'Int Int Array Str', 'the value a container starts with';
    is @a[0].container.VAR.^name, 'Scalar', '... which is a Scalar';
    ok @a[0].container =:= @a[0].container, '... one per attribute';
    is @a[1].container, 7, 'is default gives its value';
}
