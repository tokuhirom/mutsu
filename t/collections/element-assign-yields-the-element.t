use Test;

# An assignment to an element yields the element's own container, and its
# subscripts run once (#23785).

plan 42;

my $i;
my @a;
sub fresh() { @a = (); $i = 0 }

{
    fresh; my $r := (@a[$i++] = 5); $r = 6;
    is-deeply (@a.List, $i), ((6,), 1), 'a bind';
    fresh; my \r = (@a[$i++] = 5); r = 6;
    is-deeply (@a.List, $i), ((6,), 1), 'a sigilless declaration';
    fresh; my $d := do { @a[$i++] = 5 }; $d = 6;
    is-deeply (@a.List, $i), ((6,), 1), 'a bind to a do block';
    my %h; $i = 0; my $s := (%h{$i++} = 5); $s = 7;
    is-deeply (%h<0>, $i), (7, 1), 'a bind to a hash element';
    my %n; my $t := (%n<a><b> = 5); $t = 6;
    is %n<a><b>, 6, 'a bind to a nested element';
    fresh; my $m := (@a[$i++;0] = 5); $m = 7;
    is-deeply (@a[0][0], $i), (7, 1), 'a bind to a multi-dimensional element';
    my @l = 3, 4; my $w := (@l[*-1] = 5); $w = 9;
    is-deeply @l.List, (3, 9), 'a bind with a WhateverCode subscript';
    my Int @t; my $c := (@t[0] = 5); $c = 7;
    is @t[0], 7, 'a bind to a typed element';
    throws-like { $c = 'x' }, X::TypeCheck, 'the element keeps its type';
    fresh; my $o := (@a[$i++] += 5); $o = 9;
    is-deeply (@a.List, $i), ((9,), 1), 'a bind to a compound assignment';
}

{
    my $x; $i = 0; my $r := ($x[$i++] = 5); $r = 6;
    is-deeply ($x[0], $i), (6, 1), 'an element below a scalar';
    my class C { has @.x; has $.calls = 0; method t { $!calls++; @!x } }
    my $o = C.new; $i = 0; my $s := ($o.x[$i++] = 5); $s = 7;
    is-deeply ($o.x[0], $i), (7, 1), 'an element of an accessor';
    ($o.t[1] = 5) = 6;
    is-deeply ($o.x[1], $o.calls), (6, 1), 'a method at the root runs once';
    my class P {
        has $.reads = 0;
        method ASSIGN-POS($, $v) { "assigned $v" }
        method AT-POS($) { $!reads++; 'read' }
    }
    my $p = P.new; my $a := ($p[0] = 5);
    is-deeply ($a, $p.reads), ('assigned 5', 0), 'an ASSIGN-POS of its own gives the result';
}

{
    fresh; (@a[$i++] = 'xy') ~~ s/x/z/;
    is-deeply (@a.List, $i), (('zy',), 1), 's///';
    fresh; (@a[$i++] = 'xy') ~~ tr/x/z/;
    is-deeply (@a.List, $i), (('zy',), 1), 'tr///';
    fresh; (@a[$i++] = 5) = 6;
    is-deeply (@a.List, $i), ((6,), 1), 'an assignment';
    fresh; ((@a[$i++] = 5)) = 6;
    is-deeply (@a.List, $i), ((6,), 1), 'an assignment through two parentheses';
    fresh; (@a[$i++] = 5) += 2;
    is-deeply (@a.List, $i), ((7,), 1), '+=';
    fresh; (@a[$i++] = Any) //= 6;
    is-deeply (@a.List, $i), ((6,), 1), '//=';
    fresh; (@a[$i++] = 'xy').=uc;
    is-deeply (@a.List, $i), (('XY',), 1), '.=';
    fresh; (@a[$i++] = 'ab').=subst('a', 'c');
    is-deeply (@a.List, $i), (('cb',), 1), '.= with arguments';
    fresh; (@a[$i++] = 5)++;
    is-deeply (@a.List, $i), ((6,), 1), '++';
}

{
    fresh; for (@a[$i++] = 5) { $_ = 8 }
    is-deeply (@a.List, $i), ((8,), 1), 'for';
    fresh; for (@a[$i++] = 5) -> $x is rw { $x = 8 }
    is-deeply (@a.List, $i), ((8,), 1), 'for with an rw parameter';
    fresh; $_ = 8 for (@a[$i++] = 5);
    is-deeply (@a.List, $i), ((8,), 1), 'the for modifier';
    fresh; given (@a[$i++] = 5) { $_ = 8 }
    is-deeply (@a.List, $i), ((8,), 1), 'given';
    fresh; with (@a[$i++] = 5) { $_ = 8 }
    is-deeply (@a.List, $i), ((8,), 1), 'with';
    fresh; for ^3 { with (@a[$i++] = 3) { $_ += $i } }
    is-deeply @a.List, (4, 5, 6), 'with in a loop';
}

{
    sub rw($x is rw) { $x = 9 }
    sub raw(\x) { x = 9 }
    fresh; rw(@a[$i++] = 5);
    is-deeply (@a.List, $i), ((9,), 1), 'an rw parameter';
    fresh; raw(@a[$i++] = 5);
    is-deeply (@a.List, $i), ((9,), 1), 'a raw parameter';
    my $code = sub ($x is rw) { $x = 9 };
    fresh; $code(@a[$i++] = 5);
    is-deeply (@a.List, $i), ((9,), 1), 'a code object';
    fresh; { $_ = 9 }(@a[$i++] = 5);
    is-deeply (@a.List, $i), ((9,), 1), 'the topic of a block';
    my class M { method m($, $x is rw) { $x = 9 } }
    fresh; M.m(1, @a[$i++] = 5);
    is-deeply (@a.List, $i), ((9,), 1), 'a method';
    sub is-rw is rw { @a[$i++] = 5 }
    fresh; is-rw() = 6;
    is-deeply (@a.List, $i), ((6,), 1), 'the result of an rw sub';
    my uint8 @n; my $seen; sub value($x) { $seen = $x }
    value(@n[0] = 5);
    is-deeply ($seen, @n[0]), (5, 5), 'a value parameter of a native element';
}

{
    fresh; my $c = \(@a[$i++] = 5); $c[0] = 7;
    is-deeply (@a.List, $i), ((7,), 1), 'a capture';
    fresh; my $p = (k => (@a[$i++] = 5)); $p.value = 9;
    is-deeply (@a.List, $i), ((9,), 1), 'the value of a pair';
    fresh; my $l = ((@a[$i++] = 5), 6); $l[0] = 9;
    is-deeply (@a.List, $i), ((9,), 1), 'an element of a list';
    fresh; my %h; %h<a> := (@a[$i++] = 3); %h<a> = 4;
    is-deeply (@a.List, $i), ((4,), 1), 'a bound hash element';
    fresh; ok (@a[$i++] = 5) =:= @a[0], '=:=';
    fresh; is (@a[$i++] = 5).VAR.^name, 'Scalar', '.VAR';
}
