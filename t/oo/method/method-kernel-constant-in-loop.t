use Test;

# #14633: a method whose body is one numeric constant (`method m { 1 }`) is a
# numeric method kernel, so a loop kernel inlines `$o.m()` (ADR-22416 D4).
# Every answer must be the ordinary call's, including after the receiver's
# class changes mid-loop and for constants that are not plain Ints.

plan 9;

class C {
    has $.v;
    method m()  { 1 }
    method n()  { 2.5e0 }
    method neg() { -7 }
    method s()  { 'x' }
    method r()  { 1/3 }
}

my $o = C.new(v => 1);

{
    my $t = 0;
    my $sum = 0;
    my int $i = 0;
    while $i < 1000 { $t = $o.m(); $sum = $sum + $t; $i = $i + 1 }
    is $t, 1, 'an Int constant method in a hot loop';
    is $sum, 1000, 'every iteration saw the constant';
}

{
    my $t = 0;
    my int $i = 0;
    while $i < 1000 { $t = $o.n(); $i = $i + 1 }
    is $t, 2.5e0, 'a Num constant method in a hot loop';
}

{
    my $t = 0;
    my int $i = 0;
    while $i < 1000 { $t = $o.neg(); $i = $i + 1 }
    is $t, -7, 'a negative Int constant';
}

{
    my $t = 0;
    my int $i = 0;
    while $i < 1000 { $t = $o.s(); $i = $i + 1 }
    is $t, 'x', 'a Str constant method still answers its Str';
}

{
    my $t = 0;
    my int $i = 0;
    while $i < 1000 { $t = $o.r(); $i = $i + 1 }
    is $t, 1/3, 'a Rat constant method still answers its Rat';
}

{
    my $p = C.new(v => 1);
    my $t = 0;
    my $sum = 0;
    my int $i = 0;
    while $i < 1000 {
        $p does role { method m() { 5 } } if $i == 500;
        $t = $p.m();
        $sum = $sum + $t;
        $i = $i + 1;
    }
    is $t, 5, 'a role mixed in mid-loop answers its own method';
    is $sum, 500 + 500 * 5, 'iterations before and after the mixin';
}

{
    class D is C { method m() { 9 } }
    my $p = C.new(v => 1);
    my $t = 0;
    my $sum = 0;
    my int $i = 0;
    while $i < 1000 {
        $p = D.new(v => 1) if $i == 500;
        $t = $p.m();
        $sum = $sum + $t;
        $i = $i + 1;
    }
    is $sum, 500 + 500 * 9, 'a receiver of another class mid-loop';
}
