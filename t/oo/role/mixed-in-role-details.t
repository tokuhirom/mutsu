use Test;

# What a role brings into a class or a value beyond its own methods: protos,
# class parents, FALLBACK, attribute defaults, $?CLASS and body lexicals.

plan 14;

subtest 'a role proto wraps the candidates' => {
    plan 3;
    my role R {
        proto method m(|) { "p" ~ {*} }
        multi method m() { "0" }
        multi method m(Int $x) { "i$x" }
    }
    my class C does R { }
    is C.new.m, 'p0', 'in a class';
    is C.new.m(3), 'pi3', 'with an argument';
    is (5 but R).m, 'p0', 'in a mixin';
}

subtest 'a class that a mixed-in role inherits from' => {
    plan 6;
    my class P { method p { self!v }; method !v { "p" } }
    my role R is P { method r { "r" } }
    my $o = 5 but R;
    is $o.p, 'p', 'its method answers, and calls a private one';
    ok $o ~~ P, 'the value matches it';
    ok $o.^can('p'), '.^can finds the method';
    is $o + 1, 6, 'the value stays a number';
    my class C { }
    is (C.new but R).p, 'p', 'mixed into an object';
    is (C.new but R).^mro.map(*.^name).tail(3).join(' '), 'P Any Mu', 'and in the MRO';
}

subtest 'FALLBACK of a role' => {
    plan 4;
    my role R { method FALLBACK($name, |) { "F$name" } }
    my role A[$t] { method FALLBACK($name, |) { "F$name$t" } }
    is ("s" but R).zork, 'Fzork', 'mixed into a string';
    is ("s" but R).uc, 'S', 'not asked for what the value has';
    is R.zork, 'Fzork', 'on the role itself';
    is A[1].zork, 'Fzork1', 'on a role with arguments';
}

subtest 'attributes of a mixed-in role' => {
    plan 3;
    my role R { has Int $.n; has @.l; has $.d = 4 }
    my class C { }
    my $o = C.new;
    $o does R;
    is $o.d, 4, 'a default';
    ok $o.n === Int, 'a typed one starts as its type';
    $o.l.push(1);
    my $other = C.new;
    $other does R;
    is $other.l.elems, 0, 'an array is not shared';
}

subtest '$?CLASS in the method of a role' => {
    plan 5;
    my role R { method m { $?CLASS.^name } }
    my class C { }
    my class D does R { method k { self.R::m } }
    is (5 but R).m, 'Int+{R}', 'mixed into a number';
    is ("a" but R).m, 'Str+{R}', 'mixed into a string';
    is (C.new but R).m, 'C+{R}', 'mixed into an object';
    is D.new.k, 'D', 'called as self.R::m';
    is D.new.R::m, 'D', 'called as .R::m';
}

subtest 'the class parents of roles stand behind those of the class' => {
    plan 3;
    my class P { }
    my class Q { }
    my class A { }
    my role R is P { }
    my role S is Q { }
    my class C does R does S { }
    my class D does R does S is A { }
    is C.^mro.map(*.^name).join(' '), 'C Q P Any Mu', 'the last role first';
    is D.^mro.map(*.^name).join(' '), 'D A Q P Any Mu', 'after the own parent';
    my role T does R is Q { }
    my class E does T { }
    is E.^mro.map(*.^name).join(' '), 'E Q P Any Mu', 'a role does another';
}

subtest 'one class cannot be composed twice' => {
    plan 5;
    throws-like 'my class P { }; my role R is P { }; my class C is P does R { }',
        Exception, message => /"Package 'C' already has parent 'P'"/, 'own parent and role';
    throws-like 'my class P { }; my role R is P { }; my role S is P { }; my class C does R does S { }',
        Exception, message => /"already has parent 'P'"/, 'two roles';
    throws-like 'my class P { }; my role R is P { }; my role S is P { }; 5 but (R, S)',
        Exception, message => /"already has parent 'P'"/, 'two roles mixed in at once';
    lives-ok { EVAL 'my class P { }; my role R is P { }; my class D does R { }; my class C is D does R { }' },
        'inherited through another class';
    throws-like 'my class P { }; my role R is P { method m { } }; my role S { method m { } }; my class C is P does R does S { }',
        Exception, message => /'must be resolved'/, 'a method conflict is reported first';
}

subtest 'a method that reaches a class through two roles' => {
    plan 3;
    my $calls = 0;
    my role A { method new(|) { $calls++; callsame } }
    my role B does A { }
    my class C does A does B { }
    C.new;
    is $calls, 1, 'runs once with callsame';
    my role M { method m { "m" } }
    my role N does M { }
    my class D does N { method m { callsame() // 'none' } }
    is D.new.m, 'none', 'the class method replaces it for good';
    my class E does N { }
    is E.new.m, 'm', 'and it still answers without one';
}

subtest 'an optional parameter makes another candidate' => {
    plan 2;
    my role R { multi method m(Int $x = 1) { "r$x" } }
    my class C does R { multi method m(Int $x) { "c$x" } }
    is C.new.m, 'r1', 'the candidate of the role';
    is C.new.m(4), 'c4', 'the candidate of the class';
}

subtest '.^roles and .^concretization of a mixin' => {
    plan 4;
    my role A { }
    my role B does A { }
    my role S does A { }
    my class C does B { }
    is (5 but B).^roles.map(*.^name).head(2).join(' '), 'B A', 'a role does another';
    is (C.new but B).^roles.map(*.^name).join(' '), 'B A B A', 'the class has them too';
    is (C.new but (B, S)).^roles.map(*.^name).head(4).join(' '), 'S A B A', 'the last one first';
    is (5 but B).^concretization(A).^name, 'A', 'the concretization of an inherited role';
}

subtest 'body lexicals of a role with and without arguments' => {
    plan 4;
    my role R[$t = 4] { my $x = "r"; method m { $x ~= "." } }
    is (5 but R).m, 'r.', 'without';
    is (5 but R[3]).m, 'r.', 'with';
    is (5 but R[3]).m, 'r..', 'with, again';
    is (5 but R).m, 'r..', 'without, again';
}

subtest 'callsame to the text of a redeclared class' => {
    plan 2;
    my class D { }
    {
        my class D {
            method gist { "g" ~ callsame }
            method raku { "r" ~ callsame }
        }
        is D.gist, 'g(D)', '.gist';
        is D.raku, 'rD', '.raku';
    }
}

subtest '.*m calls the methods of a role and its class' => {
    plan 2;
    my class P { method m { "p" } }
    my role R is P { method m { "r" } }
    is (5 but R).*m.join(' '), 'r p', 'mixed into a number';
    is (5 but R).m, 'r', 'the role comes first';
}

subtest 'a method object of a mixed-in class' => {
    plan 2;
    my class P { method p { "p" } }
    my role R is P { }
    my $o = 5 but R;
    is $o.^find_method('p')($o), 'p', '.^find_method';
    is $o.P::p, 'p', '.P::p';
}
