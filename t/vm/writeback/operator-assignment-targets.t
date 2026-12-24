use Test;

# `TARGET [OP]= v` over a target that is no plain variable, a compound
# assignment used as the container it assigned to, and a `for` parameter or a
# pair that takes the container an operator chose (#23496).

plan 44;

sub infix:<foo>($a, $b) { $a * 10 + $b }
sub bump($x is rw) { $x++ }

class A {
    has $.x is rw = 3;
    has $!calls = 0;
    has $!z = 5;
    method own { $.x [+]= 4 }
    method counted is rw { $!calls++; $!z }
    method calls { $!calls }
}

{
    my $a = A.new;
    $a.x [+]= 4;
    is $a.x, 7, '[+]= on an accessor';
    $a.x [R-]= 10;
    is $a.x, 3, '[R-]= on an accessor';
    $a.x [min]= 1;
    is $a.x, 1, '[min]= on an accessor';
    $a.x [foo]= 2;
    is $a.x, 12, 'a declared infix in brackets';
    is ($a.x [+]= 1), 13, 'the result of one';
    $a.own;
    is $a.x, 17, '$.x [+]=';
}

{
    my $k = 3;
    my $n = 'k';
    $::($n) [+]= 4;
    is $k, 7, '[+]= on a symbolic name';
    $::($n) [R-]= 8;
    is $k, 1, '[R-]= on a symbolic name';
    ($k) [+]= 4;
    is $k, 5, '[+]= on a parenthesized variable';
    sub f is rw { $k }
    f() [+]= 4;
    is $k, 9, '[+]= on the result of an rw routine';
    f() foo= 1;
    is $k, 91, 'a declared infix on the result of an rw routine';
    my $j = 2;
    (0 ?? $k !! $j) [+]= 4;
    is $j, 6, '[+]= on a conditional';
    is $k, 91, 'the other arm is left alone';
}

{
    my $k;
    ($k //= 3)++;
    is $k, 4, '($k //= 3)++';
    bump($k //= 3);
    is $k, 5, 'an argument';
    bump($k ||= 3);
    is $k, 6, '||=';
    bump($k &&= 3);
    is $k, 4, '&&=';
    my $r := ($k //= 3);
    $r++;
    is $k, 5, 'a bind source';
    ($k += 3)++;
    is $k, 9, '+=';
    ($k //= 3) = 8;
    is $k, 8, 'an assignment to it';
    given $k //= 3 { $_++ }
    is $k, 9, 'given';
    my $p = a => ($k //= 3);
    $p.value = 1;
    is $k, 1, 'a pair value';
    my %h;
    (%h<a> //= 3)++;
    is %h<a>, 4, 'an element';
    bump(%h<a> //= 3);
    is %h<a>, 5, 'an element as an argument';
    my $n = 0;
    my $u;
    ($u //= do { $n++; 3 }) = 5;
    is ($u, $n), '5 1', 'the right side runs once';
    my $a = A.new;
    ($a.x //= 9) = 8;
    is $a.x, 8, 'an accessor';
    bump($a.x //= 9);
    is $a.x, 9, 'an accessor as an argument';
}

{
    my ($k, $j) = 3, 4;
    for $k || 3 -> $x is rw { $x++ }
    is $k, 4, 'for over || with an rw parameter';
    for $k // 3 <-> $x { $x++ }
    is $k, 5, 'for over // with <->';
    for $k && $j -> $x is rw { $x++ }
    is $j, 5, 'for over &&';
    for (1 ?? $k !! 3) -> $x is rw { $x++ }
    is $k, 6, 'for over a conditional';
    dies-ok { for Any // 3 -> $x is rw { $x++ } }, 'a literal operand has no container';
}

{
    my $a = A.new;
    bump($a.x // 4);
    is $a.x, 4, 'an accessor on the left of //';
    bump($a.x && $a.x);
    is $a.x, 5, 'and of &&';
    my $q := $a.x || 4;
    $q = 9;
    is $a.x, 9, 'bound';
    ($a.x // 4)++;
    is $a.x, 10, 'incremented';
    is ($a.x // 4).VAR.^name, 'Scalar', '.VAR';
    bump($a.counted // 4);
    is $a.calls, 1, 'the method runs once';
    my $p = a => $a.x;
    $p.value = 3;
    is $a.x, 3, 'a pair takes the container of an accessor';
    $p = a => $a.x // 4;
    $p.value = 4;
    is $a.x, 4, 'also through //';
    my $c = \($a.x);
    $a.x = 6;
    is $c[0], 6, 'a capture too';
    my %h = a => $a.x;
    $a.x = 7;
    is %h<a>, 6, 'a hash copies the value';
}

{
    my $u;
    my @a = 1, 2;
    my @seen;
    @seen.push($_) for $u // @a;
    is @seen, '1 2', 'for iterates the array an operator chose';
    for $u // @a -> $x is rw { $x++ }
    is @a, '2 3', 'and aliases its elements';
}
