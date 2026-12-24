use Test;

# `//`, `||` and `&&` answer one of their operands, container and all, so an
# argument, a bind source, a pair value or a capture item that is such an
# expression hands over the variable itself (#23496).

plan 38;

sub nine($x is rw) { $x = 9 }

{
    my ($k, $j) = 1, 2;
    nine($k // 3);
    is $k, 9, '// passes its defined left operand';
    nine($k && $j);
    is $j, 9, '&& passes its right operand';
    $k = 1;
    nine($k || 3);
    is $k, 9, '|| passes its true left operand';
    my $u;
    $j = 2;
    nine($u // $j);
    is $j, 9, '// passes the right operand of an undefined left one';
    $k = 0;
    nine($k && $j);
    is $k, 9, '&& passes its false left operand';
    dies-ok { nine($u // 3) }, 'a literal operand is still no container';
}

{
    my ($a, $b, $c) = Any, Any, 3;
    nine($a // $b // $c // 4);
    is $c, 9, 'a row of operands';
    ($a, $b, $c) = 1, 0, 3;
    nine($a && $b || $c);
    is ($a, $b, $c), '1 0 9', 'mixed operators';
}

{
    my @a = 1, 2, 3;
    my $i = 0;
    nine(@a[$i++] // 3);
    is @a, '9 2 3', 'an element';
    is $i, 1, 'its subscript runs once';
    my $calls = 0;
    sub undefined { $calls++; Any }
    my $k = 2;
    nine(undefined() // $k);
    is $k, 9, 'a call on the left';
    is $calls, 1, 'the call runs once';
    my %h;
    my $q := %h<a> // 3;
    is $q, 3, 'a missing element answers the right operand';
    is %h.elems, 0, 'and creates no key';
}

{
    my $k = 1;
    my $r := $k // 3;
    $r = 5;
    is $k, 5, 'a bind source';
    my \s = $k || 3;
    s = 6;
    is $k, 6, 'a sigilless declaration';
    ($k // 3)++;
    is $k, 7, 'an increment';
    ($k || 3) = 8;
    is $k, 8, 'an assignment';
    $_++ for $k // 3;
    is $k, 9, 'for';
    given $k // 3 { $_++ }
    is $k, 10, 'given';
    is ($k // 3).VAR.name, '$k', '.VAR';
    ok ($k // 4) =:= $k, '=:=';
    my @l := ($k // 3, 4);
    @l[0] = 11;
    is $k, 11, 'a list element';
}

{
    my $k = 3;
    class M { method m($x is rw) { $x = 7 } }
    M.m($k // 3);
    is $k, 7, 'a method argument';
    my &c = -> $x is rw { $x = 8 };
    c($k // 3);
    is $k, 8, 'an argument of a code variable';
    sub left() is rw { $k // 3 }
    left() = 5;
    is $k, 5, 'the result of an is rw routine';
    sub right() { return-rw $k // 3 }
    right() = 6;
    is $k, 6, 'return-rw';
}

{
    my $k = 3;
    my $p = a => ($k // 3);
    $p.value = 5;
    is $k, 5, 'a pair value';
    $p = a => $k // 3;
    $p.value = 6;
    is $k, 6, 'a pair value without parentheses';
    $p = :a(1 ?? $k !! 3);
    $p.value = 7;
    is $k, 7, 'a colon pair with a conditional';
    sub named(:$a! is rw) { $a++ }
    named(a => (1 ?? $k !! 2));
    is $k, 8, 'a named argument';
    named(:a($k // 2));
    is $k, 9, 'a named colon argument';
    my %h = k => $k // 3;
    $k = 1;
    is %h<k>, 9, 'a hash copies the value of the pair';
}

{
    my $k = 3;
    my $c = \($k // 3);
    $k = 4;
    is $c[0], 4, 'a capture item';
    nine(|\($k // 3));
    is $k, 9, 'a slipped capture';
}

{
    my @a = 1, 2;
    my @b := @a || [3];
    @b.push(4);
    is @a, '1 2 4', 'an array operand binds itself';
    my @l = [9, 9 // 1], 4;
    is @l.elems, 2, 'a list keeps its elements';
    my $n = 3;
    my @copy = $n // 3, 4;
    $n = 9;
    is @copy, '3 4', 'an array assignment copies';
}
