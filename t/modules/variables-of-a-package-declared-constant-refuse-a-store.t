use lib 't/lib';
use Test;
need PackageConstantsWithSigils;

plan 6;

# `@K::B`, the variable of a constant that is declared with a sigil.
module K {
    constant $scalar = 1;
    constant @list   = 1, 2;
    constant @range  = 1..3;
    constant %pairs  = a => 1;
    constant @array  = [1, 2];
    our $variable = 1;
    our sub array { @array }
    module Inner { constant $scalar = 2; our $variable = 3 }
}

sub in-a-sub { $K::scalar = 2 }
subtest 'a store is refused' => {
    for (
        '$ ='           => { $K::scalar = 2 },
        '$ +='          => { $K::scalar += 2 },
        '$ ++'          => { $K::scalar++ },
        '++ $'          => { ++$K::scalar },
        '$ .='          => { $K::scalar .= succ },
        'in a list'     => { ($K::scalar, my $) = 2, 3 },
        'in a sub'      => { in-a-sub() },
        'a nested one'  => { $K::Inner::scalar = 3 },
        '@ = of a List' => { @K::list = 7 },
        '@ = of a Range' => { @K::range = 7 },
        '% ='           => { %K::pairs = b => 7 },
    ) -> $case {
        dies-ok { $case.value.() }, $case.key;
    }
    is $K::scalar, 1, 'the scalar is as it was';
    is $K::Inner::scalar, 2, 'the nested one too';
    is @K::list.join(' '), '1 2', 'the List too';
    is @K::range.join(' '), '1 2 3', 'the Range too';
    is %K::pairs<a>, 1, 'the Map too';
}

subtest 'the error names the value' => {
    throws-like { $K::scalar = 2 }, X::Assignment::RO, '$', message => 'Cannot modify an immutable Int (1)';
    throws-like { @K::list = 2 }, X::Assignment::RO, '@', message => 'Cannot modify an immutable Int (1)';
}

subtest 'a thread is refused too' => {
    dies-ok { await start { $K::scalar = 2 } }, 'the store in a thread';
    is $K::scalar, 1, 'the scalar is as it was';
}

subtest 'an Array takes a store' => {
    @K::array = 7;
    is-deeply K::array(), [7], 'the package sees it';
    @K::array.push(8);
    is-deeply K::array(), [7, 8], 'and the next one';
}

subtest 'an `our` variable takes a store' => {
    $K::variable = 2;
    $K::variable++;
    is $K::variable, 3, 'of the package';
    $K::Inner::variable = 4;
    is $K::Inner::variable, 4, 'of a nested one';
    for 1 .. 2 { my $scalar = $_; $scalar = 9; is $scalar, 9, 'a variable of the name elsewhere' }
}

subtest 'the constants of a loaded module' => {
    throws-like { $PackageConstantsWithSigils::scalar = 2 }, X::Assignment::RO, '$', message => 'Cannot modify an immutable Int (1)';
    throws-like { @PackageConstantsWithSigils::list = 7 }, X::Assignment::RO, '@', message => 'Cannot modify an immutable Int (1)';
    dies-ok { %PackageConstantsWithSigils::pairs = b => 7 }, '%';
    is $PackageConstantsWithSigils::scalar, 1, 'the scalar is as it was';
    is @PackageConstantsWithSigils::list.join(' '), '1 2', 'the List too';
    is %PackageConstantsWithSigils::pairs<a>, 1, 'the Map too';
}
