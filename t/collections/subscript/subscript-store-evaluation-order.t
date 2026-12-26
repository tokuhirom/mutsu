use v6;
use Test;

# A store below several subscripts evaluates each subscript once, from left to
# right, and then the value (#24340).

plan 33;

my @seen;
sub f($x) { @seen.push($x); $x }
sub order(&code) { @seen = (); code(); my $seen = @seen.join; @seen = (); $seen }

{
    my %h;
    is order({ %h{f 1}{f 2} = f 3 }), '123', 'two subscripts, then the value';
    is order({ %h{f 4}{f 5}{f 6} = f 7 }), '4567', 'three subscripts';
    is order({ %h{f 1}[f 2]{f 3}{f 4} = f 5 }) , '12345', 'mixed subscripts'
        if %h{1}:delete;
    is order({ %h{f 8}{f 9} := f 3 }), '893', 'a bind';
    my @a = [1, 2, 3], [4, 5, 6];
    is order({ @a[f 1;f 2] = f 3 }), '123', 'semicolon subscripts';
    is @a.raku, [[1, 2, 3], [4, 5, 3]].raku, '... store the element';
    my $o = class { has %.h }.new;
    is order({ $o.h{f 1}{f 2} = f 3 }), '123', 'below an accessor';
}

{
    my %h;
    is order({ %h{f 1}{f 2} += f 3 }), '123', '`+=` evaluates each subscript once';
    is order({ %h{f 1}{f 2} ~= f 4 }), '124', '`~=`';
    is order({ %h{f 1}{f 5} //= f 6 }), '156', '`//=` that stores';
    is order({ %h{f 1}{f 5} //= f 6 }), '15', '`//=` that keeps';
    is order({ %h{f 1}{f 2}{f 3} ||= f 4 }), '1234', '`||=`, three deep' if %h{1}:delete;
    is order({ %h{f 7}{f 2} max= f 3 }), '723', '`max=`';
    is order({ %h{f 8}{f 2} (|)= f 3 }), '823', '`(|)=`';
    is order({ %h{f 7}{f 2}++ }), '72', '`++` after';
    is order({ --%h{f 7}{f 2} }), '72', '`--` before';
    is order({ %h{f 7}{f 2} .= Str }), '72', '`.=`';
}

{
    my %h;
    my $i = 1;
    %h{$i++}{$i++} += $i++;
    is %h.raku, {1 => {2 => 3}}.raku, '`$i++` in each operand of `+=`';
    is $i, 4, '... runs once in each';
    my @a = [1, 2, 3], [4, 5, 6];
    $i = 0;
    @a[$i++][$i++]++;
    is @a.raku, [[1, 3, 3], [4, 5, 6]].raku, '`$i++` in each subscript of `++`';
    is $i, 2, '... runs once in each';
    my $h;
    $i = 0;
    $h{$i++}{$i++} //= $i;
    is $h.raku, ${0 => {1 => 2}}.raku, '`//=` on an undefined scalar';
}

# The value may change the variable a subscript read. The last subscript of a
# plain `=` is read when the value is stored.
{
    my (%a, %b, %c, %d, %e);
    my $i = 1; %a{$i}{2} = do { $i = 9; 5 };
    is %a.raku, {1 => {2 => 5}}.raku, 'an earlier subscript is read before the value';
    $i = 1; %b{$i}{$i} = do { $i = 9; 5 };
    is %b.raku, {1 => {9 => 5}}.raku, 'the last one after it';
    $i = 1; %c{$i}{$i} += do { $i = 9; 5 };
    is %c.raku, {1 => {1 => 5}}.raku, '`+=` has read the element by then';
    $i = 1; %d{$i} = $i++;
    is %d.raku, {2 => 1}.raku, 'the only subscript is the last one';
    my $j = 1;
    sub bump { $j = 7 }
    %e{$j}{2} //= bump;
    is %e.raku, {1 => {2 => 7}}.raku, 'a routine that writes the variable';
}

# Clifford's cache.
{
    sub cached($i is copy, $j) {
        (state %){$i}{$j} //= do {
            my $n = 0;
            while $i { $n += $i +& $j; $i +>= 1 }
            $n
        }
    }
    is (cached(6, 3), cached(6, 3), cached(0, 3), cached(5, 1)).join(','), '6,6,0,2',
        'a cache keyed by a parameter the computation changes';
}

{
    my %h;
    my $r := (%h{f 1}{f 2} += f 3);
    $r = 9;
    is %h{1}{2}, 9, 'the result of `+=` is the element';
    sub set($x is rw) { $x = 8 }
    set(%h{f 1}{f 2} += f 3);
    is %h{1}{2}, 8, '... also as an `is rw` argument';
}

{
    my @a = [1, 2], [3, 4];
    @seen = ();
    @a[f 0][*-1] += f 3;
    is @a.raku, [[1, 5], [3, 4]].raku, 'a `*-1` below another subscript';
    is @seen.join, '03', '... whose subscripts run once';
    my %h;
    my @r = 5, 6;
    %h{f 1}{f(2), 3} = @r;
    is %h.raku, {1 => {2 => 5, 3 => 6}}.raku, 'a slice as the last subscript';
}
