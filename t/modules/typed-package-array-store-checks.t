use Test;

# A whole store into the typed array or hash of a package checks the type (#26072)

plan 15;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    module M0 { our Int %c; our Int @d; our Int $e }; try { %M0::c = a => "s" }; out $!.^name, %M0::c;
    is @out.join('~'), 'X::TypeCheck::Assignment{}', 'module M0 { our Int %c; our Int @d; our Int $e }; try { %M0::c = a => "s" }; say $!.^name, %M0::c';
}

{
    @out = ();
    module M1 { our Int %c; our Int @d; our Int $e }; try { @M1::d = "s" }; out $!.^name, @M1::d;
    is @out.join('~'), 'X::TypeCheck::Assignment[]', 'module M1 { our Int %c; our Int @d; our Int $e }; try { @M1::d = "s" }; say $!.^name, @M1::d';
}

{
    @out = ();
    module M2 { our Int %c; our Int @d; our Int $e }; @M2::d = 1,2; %M2::c = a=>1; out @M2::d.raku, %M2::c.raku;
    is @out.join('~'), 'Array[Int].new(1, 2)(my Int % = :a(1))', 'module M2 { our Int %c; our Int @d; our Int $e }; @M2::d = 1,2; %M2::c = a=>1; say @M2::d.raku, %M2:';
}

{
    @out = ();
    module M3 { our Int @d }; try { @M3::d = 1, "s" }; out $!.message;
    is @out.join('~'), 'Type check failed for an element of @d; expected Int but got Str ("s")', 'module M3 { our Int @d }; try { @M3::d = 1, "s" }; say $!.message';
}

{
    @out = ();
    module M4 { our Int %c }; try { %M4::c = a=>1, b=>"s" }; out $!.message;
    is @out.join('~'), 'Type check failed for an element of %c; expected Int but got Str ("s")', 'module M4 { our Int %c }; try { %M4::c = a=>1, b=>"s" }; say $!.message';
}

{
    @out = ();
    module M5 { our Int @d }; try { @M5::d.push("s") }; out $!.^name;
    is @out.join('~'), 'X::TypeCheck::Assignment', 'module M5 { our Int @d }; try { @M5::d.push("s") }; say $!.^name';
}

{
    @out = ();
    module M6 { our Int @d; our sub f { @d } }; try { @M6::d = "s" }; out M6::f;
    is @out.join('~'), '[]', 'module M6 { our Int @d; our sub f { @d } }; try { @M6::d = "s" }; say M6::f';
}

{
    @out = ();
    my class M7 { our Str @d }; try { @M7::d = 1,2 }; out $!.^name, @M7::d;
    is @out.join('~'), 'X::TypeCheck::Assignment[]', 'my class M7 { our Str @d }; try { @M7::d = 1,2 }; say $!.^name, @M7::d';
}

{
    @out = ();
    module M8 { our Int %c{Str} }; try { %M8::c = a => "s" }; out $!.^name;
    is @out.join('~'), 'X::TypeCheck::Assignment', 'module M8 { our Int %c{Str} }; try { %M8::c = a => "s" }; say $!.^name';
}

{
    @out = ();
    module M9 { our Int %c{Int} }; try { %M9::c = a => 1 }; out $!.^name;
    is @out.join('~'), 'X::TypeCheck::Binding::Parameter', 'module M9 { our Int %c{Int} }; try { %M9::c = a => 1 }; say $!.^name';
}

{
    @out = ();
    module M10 { our Int @d }; try { @M10::d .= map(*.Str) }; out $!.^name; ;
    is @out.join('~'), 'Nil', 'module M10 { our Int @d }; try { @M10::d .= map(*.Str) }; say $!.^name; ';
}

{
    @out = ();
    module M12 { our Int @d = 1,2 }; @M12::d = Empty; @M12::d = Nil; out @M12::d.raku;
    is @out.join('~'), 'Array[Int].new(Int)', 'module M12 { our Int @d = 1,2 }; @M12::d = Empty; @M12::d = Nil; say @M12::d.raku';
}

{
    @out = ();
    module M13 { our Int @d }; { try { @M13::d = "s" }; out $!.^name };
    is @out.join('~'), 'X::TypeCheck::Assignment', 'module M13 { our Int @d }; { try { @M13::d = "s" }; say $!.^name }';
}

{
    @out = ();
    module M14 { our Int @d }; sub f { @M14::d = "s" }; try f(); out $!.^name ;
    is @out.join('~'), 'X::TypeCheck::Assignment', 'module M14 { our Int @d }; sub f { @M14::d = "s" }; try f(); say $!.^name ';
}

{
    @out = ();
    module M15 { our Int @d }; try { @::("M15::d") = "s" }; out $!.^name ;
    is @out.join('~'), 'X::TypeCheck::Assignment', 'module M15 { our Int @d }; try { @::("M15::d") = "s" }; say $!.^name ';
}
