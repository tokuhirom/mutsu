use Test;

plan 35;

# A `my method` is a routine lexical to the class body.
{
    sub f($v) {
        my class C {
            my method hidden($x) { $x + 1 }
            method by-name($x) { hidden(self, $x) }
            method by-code($x) { self.&hidden($x) }
            method by-value($x) { my &h = &hidden; h(self, $x) }
        }
        (C.by-name($v), C.by-code($v), C.by-value($v)).join(',');
    }
    is f(3), '4,4,4', 'a class in a sub finds its my method';
    is f(4), '5,5,5', '... also when the sub runs again';
}
{
    sub make { my class C { my method hidden($x) { $x }; method m($x) { hidden(self, $x) } }; C }
    my ($a, $b) = make, make;
    is $a.m(1), 1, 'a class handed out of its sub keeps its my method';
    is $b.m(2), 2, '... also the class of a second run';
}
{
    my @got;
    for 1, 2 -> $x { my class C { my method hidden { $x }; method m { hidden(self) } }; @got.push: C.m }
    is-deeply @got, [1, 2], 'a my method in a loop body sees the variable of its round';
}

# Each class has its own.
{
    my class A { my method h { 'A' }; method m { h(self) }; method v { &h(self) } }
    my class B { my method h { 'B' }; method m { h(self) }; method v { &h(self) } }
    is A.m ~ B.m, 'AB', 'two classes with a my method of one name';
    is A.v ~ B.v, 'AB', '... also through &name';
}
{
    sub h($) { 'outer' }
    my class A { my method h { 'A' }; method m { h(self) } }
    my class B { method m { h(self) } }
    is A.m, 'A', 'a my method is found before an outer sub';
    is B.m, 'outer', '... which another class still sees';
    is h(1), 'outer', '... and so does the code after the classes';
}
{
    my class A { my method h { 'A' }; method m { h(self) }; class I { method m { h(A) } } }
    is A::I.m, 'A', 'a class in the class body sees the my method';
    my class D is A { method d { self.m } }
    is D.d, 'A', 'an inherited method keeps the my method of its class';
}
{
    my class A { method m { h(self) }; my method h { 'later' } }
    is A.m, 'later', 'a my method declared after its caller';
    my class M { my method h { 'A' }; method m { [1].map({ h(self) }).join } }
    is M.m, 'A', 'a call in a block of a method';
}
throws-like 'my class C { my method hidden { } }; C.hidden', X::Method::NotFound,
    'it is no method of the class';

# The invocant
{
    my class C {
        has $.x = 3;
        my method implicit { $!x + $.x + self.x }
        my method named($s: $y) { $!x + $s.x + self.x + $y }
        my method sigilless(\s: ) { s.x }
        my method private-call { self!p }
        method !p { 'p' }
        method a { implicit(self) }
        method b { named(self, 1) }
        method c { sigilless(self) }
        method d { private-call(self) }
        method kind { &implicit.^name ~ ' ' ~ &implicit.name }
    }
    is C.new.a, 9, 'self and attributes in a my method';
    is C.new.b, 10, '... with a named invocant';
    is C.new.c, 3, '... with a sigilless invocant';
    is C.new.d, 'p', 'a private method called from a my method';
    is C.kind, 'Method implicit', 'its code object is a Method';
}
{
    my class C {
        has $.v is rw = 1;
        my method slot is rw { $!v }
        method set($x) { slot(self) = $x; $!v }
        my method typed(Int $x --> Str) { ~$x }
        method t($x) { typed(self, $x) }
    }
    is C.new.set(5), 5, 'a my method that is rw';
    is C.new.t(5), '5', 'a my method with a return type';
    dies-ok { C.new.t('a') }, '... and a typed parameter';
    my class N { my method h { %_.keys.join }; method m { h(self, :x) } }
    is N.m, 'x', 'a my method takes any named argument';
}

# An `our method` is one of the package too.
{
    my class C {
        our method shared($x) { $x }
        method m($x) { shared(self, $x) }
        method v($x) { &shared(self, $x) }
        method d($x) { self.&shared($x) }
    }
    is C.m(3), 3, 'an our method by its short name';
    is C.v(3), 3, '... through &name';
    is C.d(3), 3, '... as a call on self';
    is C::shared(C, 4), 4, '... by its long name';
    is C::<&shared>(C, 5), 5, '... from the stash';
    nok C.^can('shared'), '... and not as a method';
}

# A role's
{
    my role R { my method hidden($x) { $x }; method m($x) { hidden(self, $x) } }
    my class C does R { }
    is C.m(3), 3, 'a my method of a role';
    my role P[$n] { my method hidden { $n }; method m { hidden(self) } }
    my class X does P[1] { }
    my class Y does P[2] { }
    is X.m, 1, 'a my method of a parameterized role';
    is Y.m, 2, '... for each argument';
}

# Outside a class
{
    my method named($s: $y) { self ~ $s ~ $y }
    is named(3, 4), '334', 'a my method outside a class binds self and its named invocant';
    is 5.&named(6), '556', '... also as .&name';
}
