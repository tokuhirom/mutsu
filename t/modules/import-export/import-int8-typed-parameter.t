use Test;
use lib $?FILE.IO.parent(3).add('lib');

# An imported type spelled like a native one types a parameter as itself, not
# as the native type (#24752).

plan 3;

subtest 'a type its trait exports' => {
    plan 11;
    use OwnInt8;

    sub named(int8 $a) { $a }
    is named(3), 3, 'a sub takes a value of the type';
    dies-ok { named(300) }, 'and refuses another, which it does not truncate';

    class C { method m(int8 $a) { $a } }
    is C.m(3), 3, 'a method too';
    dies-ok { C.m(300) }, 'and refuses the other';

    my &block = -> int8 $a { $a };
    is block(3), 3, 'a block too';
    dies-ok { block(300) }, 'and refuses the other';

    multi pick(int8 $a) { 'own' }
    multi pick($a) { 'any' }
    is (pick(300), pick(3), pick(300), pick(3)), <any own any own>,
        'a multi asks the type for each value';

    sub copied(int8 $a is copy) { $a = 300; $a }
    is copied(3), 300, 'an `is copy` one holds what the base type does';

    is EVAL('sub f(int8 $a) { $a }; f(3)'), 3, 'an EVAL reads the name so too';
    dies-ok { EVAL 'sub f(int8 $a) { $a }; f(300)' }, 'and refuses the other';

    sub defaulted(int8 :$a = 5) { $a }
    is defaulted(), 5, 'a named one takes its default';
}

subtest 'an `our` type' => {
    plan 5;
    use OwnInt8Our;

    sub named(int8 $a) { $a }
    is named(3), 3, 'a sub takes a value of the type';
    dies-ok { named(300) }, 'and refuses another';

    multi pick(int8 $a) { 'own' }
    multi pick($a) { 'any' }
    is (pick(300), pick(3)), <any own>, 'a multi asks the type';

    sub copied(int8 $a is copy) { $a = 300; $a }
    is copied(3), 300, 'an `is copy` one holds what the base type does';
    dies-ok { EVAL 'sub f(int8 $a) { $a }; f(300)' }, 'an EVAL refuses too';
}

subtest 'a type an export hook hands out' => {
    plan 6;
    use OwnInt8Hook;

    sub named(int8 $a) { $a }
    is named(3), 3, 'a sub takes a value of the type';
    throws-like { named(300) }, X::TypeCheck::Binding::Parameter, 'and refuses another',
        message => /^ 'Constraint type check failed' .* 'expected int8 but got Int (300)'/;

    class D {
        multi method pick(int8 $a) { 'own' }
        multi method pick($a) { 'any' }
    }
    is (D.pick(300), D.pick(3)), <any own>, 'a multi method asks the type';

    multi pick(int8 $a) { 'own' }
    multi pick($a) { 'any' }
    is (pick(300), pick(3)), <any own>, 'a multi sub asks the type';

    sub copied(int8 $a is copy) { $a = 300; $a }
    is copied(3), 300, 'an `is copy` one holds what the base type does';
    dies-ok { EVAL 'sub f(int8 $a) { $a }; f(300)' }, 'an EVAL refuses too';
}
