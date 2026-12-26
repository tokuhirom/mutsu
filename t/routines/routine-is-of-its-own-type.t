use Test;

plan 5;

# A routine is of the type its own `.WHAT` answers, whatever its return type
# and its core traits compose into it (#24603).

subtest 'a core routine' => {
    plan 5;
    ok &abs ~~ &abs.WHAT, '&abs ~~ &abs.WHAT';
    ok &abs.isa(&abs.WHAT), '&abs.isa(&abs.WHAT)';
    ok &sin ~~ &abs.WHAT, 'two pure routines have one type';
    is (&sin, &abs, 3).grep(&abs.WHAT).elems, 2, 'grep with the type';
    nok Sub ~~ &abs.WHAT, 'Sub is not a pure one';
}

subtest 'traits' => {
    plan 6;
    sub pure is pure { 1 }
    sub plain { 2 }
    ok &pure ~~ &pure.WHAT, 'smartmatch';
    ok &pure.isa(&pure.WHAT), '.isa';
    nok &plain ~~ &pure.WHAT, 'a plain sub is not of the pure type';
    nok &plain.isa(&pure.WHAT), '... by .isa either';
    ok &pure ~~ &plain.WHAT, 'a pure sub is a Sub';
    ok &pure.WHAT.isa(&abs.WHAT), 'the type objects too';
}

subtest 'return types' => {
    plan 7;
    sub int(--> Int) { 1 }
    sub str(--> Str) { 'a' }
    sub pure-int(--> Int) is pure { 1 }
    ok &int ~~ &int.WHAT, 'smartmatch';
    ok &int.isa(&int.WHAT), '.isa';
    nok &int ~~ &str.WHAT, 'another return type';
    ok &pure-int ~~ &int.WHAT, 'the trait is composed after the return type';
    nok &pure-int ~~ &abs.WHAT, 'a pure sub without a return type is another type';
    my $block = -> --> Int { 1 };
    ok $block ~~ $block.WHAT, 'a block';
    nok $block ~~ &int.WHAT, 'a block is no Sub';
}

subtest 'methods and mixins' => {
    plan 5;
    my class A { method m(--> Int) { 1 } }
    my $m = A.^find_method('m');
    ok $m ~~ $m.WHAT, 'a method';
    ok $m.isa($m.WHAT), '... by .isa';
    my role R { }
    sub f(--> Int) { 1 }
    my $c = &f but R;
    ok $c ~~ $c.WHAT, 'a role mixed into a routine';
    ok $c ~~ &f.WHAT, '... leaves it of the type of the routine';
    nok &f ~~ $c.WHAT, '... but not the other way round';
}

subtest '.isa with a composed type' => {
    plan 5;
    my role R { }
    my class C { }
    nok 5.isa(&abs.WHAT), 'a number';
    nok 1.isa((1 but R).WHAT), 'a number without the role';
    ok (C but R).isa(C but R), 'the same composition';
    nok C.isa(C but R), 'the class without the role';
    nok Sub.isa(&abs.WHAT), 'Sub';
}
