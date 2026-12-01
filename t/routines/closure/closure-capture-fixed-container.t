use Test;

# A closure may capture an `@`/`%` variable whose binding nothing changes as
# the container itself (#19693, ADR-12529 §2.1). Every write the closure must
# see goes into that container; a variable that IS rebound or reassigned keeps
# the by-name read. Every expected value was checked against rakudo.

plan 12;

{
    sub f() {
        my @r = 1, 2;
        my &c = { @r[0] ~ '/' ~ @r.elems };
        @r.push: 3;
        @r[0] = 9;
        c()
    }
    is f(), '9/3', 'push and element store after capture are seen';
}

{
    sub f(@w) {
        my %h = x => 1;
        my &c = -> { @w[0] ~ %h<x> };
        @w[0] = 5;
        %h<x> = 7;
        c()
    }
    is f([1]), '57', 'an @ parameter and a % local';
}

{
    sub f() { my @r = 1; my &c = { @r }; @r = 4, 5; c() }
    is-deeply f(), [4, 5], 'a whole-container assignment after capture';
}

{
    sub f() { my @r = 1; my &c = { @r }; @r = 1..*; c()[^3] }
    is-deeply f(), (1, 2, 3), 'a lazy assignment after capture';
}

{
    sub f() { my @r = 1; my &c = { @r }; @r := [7]; c() }
    is-deeply f(), [7], 'a rebind after capture';
}

{
    sub f() { my @r = 1; my &w = { @r = 3 }; my &c = { @r }; w(); c() }
    is-deeply f(), [3], 'an assignment from another closure';
}

{
    sub f() { my @r = 1; my &w = { @r := [8] }; my &c = { @r }; w(); c() }
    is-deeply f(), [8], 'a rebind from another closure';
}

{
    sub f() {
        my @out;
        for ^3 -> $i { my @r = $i; @out.push: { @r[0] } }
        @out».().List
    }
    is-deeply f(), (0, 1, 2), 'each iteration captures its own @r';
}

{
    sub f() {
        my @r = 1, 2;
        my &outer = { my &inner = { @r[1] }; inner() };
        @r[1] = 8;
        outer()
    }
    is f(), 8, 'a closure nested in a closure sees the same container';
}

{
    sub f() { my @r = 1; my &c = { @r.elems }; temp @r = 1, 2, 3; c() }
    is f(), 3, 'a temp assignment after capture';
}

{
    proto r(|) {*}
    multi r(@words, $n) {
        my @k = 10, 20;
        my $s = 0;
        for ^$n {
            $s = reduce -> $a, $j { $a + (BEGIN [1, 2])[$j] + @words[$j] + @k[$j] }, 0, |^2;
        }
        $s
    }
    is r([1, 2], 2), 36, 'the ripemd shape: a reduce lambda over a multi\'s captures and a BEGIN value';
}

{
    my @log;
    sub f(@a) { my &c = { @a.join(',') }; @a.push: 'x'; c() }
    is f(@log), 'x', 'the caller\'s array, through the parameter';
}
