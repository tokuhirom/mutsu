use Test;

plan 4;

# `K::B` is what the constant stands for, not the variable `$K::B`.
module K {
    constant B = 4;
    constant @list = 1, 2;
    constant Array = [1, 2];
    constant Hash = { a => { b => 1 } };
    constant None = Any;
    constant List = (1, 2);
    class C {}
    enum E <x y>;
    our $v = 1;
    our sub inside { K::B = 2 }
}

subtest 'a constant named with its package refuses a store' => {
    for (
        '='    => { K::B = 2 },
        '= as a value' => { my $z = (K::B = 2) },
        '= in the middle' => { my $z = K::B = 2 },
        '+='   => { K::B += 2 },
        'min=' => { K::B min= 2 },
        '&&='  => { K::B &&= 2 },
        '.='   => { K::B .= succ },
        'in parentheses' => { (K::B) = 2 },
        'through GLOBAL' => { GLOBAL::K::B = 2 },
        'inside the package' => { K::inside() },
        'an enum value' => { K::x = 2 },
        'a class' => { K::C = 2 },
        'a class, .=' => { K::C .= new },
        '//= of an undefined one' => { K::None //= 2 },
        'an element' => { K::List[0] = 2 },
    ) -> $case {
        dies-ok { $case.value.() }, $case.key;
    }
    throws-like { K::B = 2 }, X::Assignment::RO, 'the error', message => 'Cannot modify an immutable Int (4)';
    is K::B, 4, 'the constant is as it was';
    is (K::B ||= 2), 4, '||= keeps a true one';
}

subtest 'a store goes into the container a constant stands for' => {
    K::Array = 7, 8, 9;
    is-deeply K::Array, [7, 8, 9], 'an array';
    K::Array[0] = 1;
    K::Array[1]++;
    K::Array[2] += 5;
    is-deeply K::Array, [1, 9, 14], 'its elements';
    K::Array .= reverse;
    is-deeply K::Array, [14, 9, 1], '.=';
    K::Hash<a><b> = 5;
    K::Hash<c> = 6;
    is K::Hash<a><b>, 5, 'an element below an element';
    is K::Hash<c>, 6, 'a new key';
    K::Hash<a>:delete;
    is K::Hash.keys.join, 'c', ':delete';
}

subtest 'a variable of the same name is another thing' => {
    $K::B = 9;
    is $K::B, 9, 'it takes the value';
    is K::B, 4, 'the constant does not';
    $K::v = 5;
    $K::v += 2;
    is $K::v, 7, 'an `our` variable';
}

subtest 'a bind is refused at compile time' => {
    throws-like 'module L { constant B = 4 }; L::B := 2', X::Bind::Rebind, 'a constant', target => 'L::B';
    throws-like 'OUR::B := 2', X::Bind, 'a symbol of a pseudo-package';
}
