use Test;

# Rakudo adds an implicit `*%_` to the signature of a method, never `*@_`: a
# method that reads `@_` outside a block of its own is refused at compile
# time, so every such probe is an EVAL.

plan 9;

throws-like 'class B { method m { @_.elems } }', Exception,
    message => /'cannot be used in a method'/,
    '@_ in a method of a class';

throws-like 'class C { submethod m { @_.elems } }', Exception,
    message => /'cannot be used in a method' .* 'submethod m'/,
    '... of a submethod';

throws-like 'role R { method m { @_.elems } }', Exception,
    message => /'cannot be used in a method'/,
    '... of a role';

throws-like 'class F { method m { my $r = do { @_ }; $r.elems } }', Exception,
    '@_ in the block of a `do` in a method';

{
    class D { method m { %_.elems } }
    is D.new.m(a => 1, b => 2), 2, 'a method has an implicit *%_';
}

{
    class E { method m(*@_) { @_.elems } }
    is E.new.m(1, 2, 3), 3, 'a method can declare *@_';
}

{
    class G { method m { my &b = { @_.elems }; b(1, 2) } }
    is G.new.m, 2, 'a block in a method has its own @_';
}

{
    class H { method m(*@_) { my $s = sub { @_.elems }; $s() } }
    is H.new.m(1, 2), 2, 'a sub in a method reads the @_ the method declares';
}

{
    sub f { @_.elems }
    is f(1, 2, 3), 3, 'a sub has an implicit *@_';
}
