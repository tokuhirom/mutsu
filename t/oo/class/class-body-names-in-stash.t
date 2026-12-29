use Test;

# `MY::` and `OUTER::` in the body of a class or role (#25457).

plan 31;

{
    my @got;
    class A1 {
        my $e = "M";
        my @a = 1, 2;
        my %h = k => 1;
        my &g = { 7 };
        my \z = 5;
        constant K = 6;
        my $k = '$e';
        @got.push: MY::<$e>:exists, MY::<$q>:exists, MY::{$k}, MY::<K>, MY::<z>;
        @got.push: MY::<&g>(), MY::{'@a'}.elems, MY::{'%h'}<k>;
        @got.push: MY::<$e>:p, MY::<$K>:exists;
        @got.push: MY::.keys.grep('$e').elems, MY::<$e>.VAR.^name;
    }
    is-deeply @got[0, 1], (True, False), ':exists of a variable';
    is @got[2], 'M', 'a computed key';
    is @got[3], 6, 'a constant';
    is @got[4], 5, 'a sigilless variable';
    is @got[5], 7, 'a code variable';
    is @got[6], 2, 'an array under a computed key';
    is @got[7], 1, 'a hash under a computed key';
    is-deeply @got[8], ('$e' => 'M'), ':p';
    is-deeply @got[9], False, 'a constant has no $ entry';
    is @got[10], 1, 'a variable is among the keys';
    is @got[11], 'Scalar', 'the entry is the container';
}

{
    my @got;
    class A2 {
        my $e = 1;
        my $r := MY::<$e>;
        $r = 2;
        my @a = 1;
        my $s := MY::<@a>;
        $s.push(3);
        my $t := $MY::e;
        @got.push: $e, @a.elems;
        $t = 4;
        @got.push: $e;
        method m { $r = 9; $e }
    }
    is @got[0], 2, 'a bind to an entry is a bind to the variable';
    is @got[1], 2, 'the same for an array';
    is @got[2], 4, 'the same for $MY::e';
    is A2.m, 9, 'and seen from a method';
}

{
    my @got;
    class A3 {
        my enum E <aa bb>;
        my subset S3 of Int;
        my regex r { a }
        @got.push: MY::<aa>:exists, MY::<bb>.value, MY::<E>.^name, MY::<S3>:exists, MY::<&r>:exists;
    }
    is-deeply @got[0], True, 'an enum key';
    is @got[1], 1, 'its value';
    like @got[2], /E $/, 'the enum';
    is-deeply @got[3], True, 'a subset';
    is-deeply @got[4], True, 'a rule';
}

my @role-got;
role R4[$t] {
    my $e = $t;
    my $k = '$t';
    @role-got.push: MY::<$e>:exists, MY::{$k};
}
class A4 does R4[3] { }
is-deeply @role-got, [True, 3], 'a role body and its parameter';

{
    my @got;
    my $e = 0;
    my @a = 0;
    class A5 {
        my $e = 1;
        my @a = 1, 2;
        my $k = '$e';
        @got.push: OUTER::{$k}, OUTER::<$e>:p, OUTER::{'@a'}.elems;
        { @got.push: OUTER::{$k}, OUTER::OUTER::{$k} }
        class A6 {
            my $e = 2;
            @got.push: OUTER::{$k}, MY::{$k};
        }
    }
    is @got[0], 0, 'OUTER:: with a computed key in a class body';
    is-deeply @got[1], ('$e' => 0), 'OUTER:: with :p';
    is @got[2], 1, 'OUTER:: of an array';
    is @got[3, 4], '1 0', 'from a block in the body';
    is @got[5, 6], '1 2', 'from a class in the class';
}

{
    my $k = '$e';
    my $e = 0;
    {
        my $e = 1;
        is OUTER::{$k}, 0, 'OUTER:: with a computed key in a block';
        { is (OUTER::{$k}, OUTER::OUTER::{$k}), '1 0', 'from a block in the block' }
    }
    sub f($e) { OUTER::{$k} }
    is f(3), 0, 'in a routine with a parameter of the name';
    my $c = { my $e = 1; OUTER::{$k} };
    $e = 4;
    is $c(), 4, 'in a closure';
    is EVAL('OUTER::{$k}'), 4, 'in an EVAL';
}
