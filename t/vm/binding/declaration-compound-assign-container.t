use Test;

# `my $n OP= v` in an expression is the container of the variable it declares,
# as `my $n = v` is (#23865).

plan 52;

sub nine($p is rw) { $p = 9 }

{ (my $n //= 3)++; is $n, 4, '(my $n //= 3)++' }
{ ++(my $n //= 3); is $n, 4, '++(my $n //= 3)' }
{ (my Int $n //= 3)--; is $n, 2, '(my Int $n //= 3)--' }
{ (my $n min= 3)++; is $n, 4, '(my $n min= 3)++' }
{ (our $our //= 3)++; is $our, 4, '(our $n //= 3)++' }
{ (my int $n += 3)++; is $n, 4, '(my int $n += 3)++' }
{
    my @seen;
    for ^2 { (state $n += 3)++; @seen.push($n) }
    is @seen, (4, 8), '(state $n += 3)++ keeps adding to the one variable';
}

{ (my $n += 3) += 2; is $n, 5, '(my $n += 3) += 2' }
{ (my $n ||= 3) = 9; is $n, 9, '(my $n ||= 3) = 9' }
{ (my $n max= 3) = 1; is $n, 1, '(my $n max= 3) = 1' }
{ (my $n ~= "a") ~= "b"; is $n, 'ab', '(my $n ~= "a") ~= "b"' }
{ (my $n //= 3).=succ; is $n, 4, '(my $n //= 3).=succ' }
{ my $n; ($n //= 3).=succ; is $n, 4, '($n //= 3).=succ' }
{ (my $n //= "abc") ~~ s/b/x/; is $n, 'axc', '(my $n //= "abc") ~~ s///' }
throws-like { (my Str $n ~= "a") = 3 }, X::TypeCheck::Assignment, 'the declared type holds';

{ my $x := (my $n //= 3); $x = 8; is $n, 8, 'bound with :=' }
{ my \x = (my $n //= 3); x = 5; is $n, 5, 'my \x = (my $n //= 3)' }
{ my \x = my $n += 3; x = 5; is $n, 5, 'my \x = my $n += 3' }
{ my \x := (my $n //= 3); x = 5; is $n, 5, 'my \x := (my $n //= 3)' }
{ my $n; my \x = ($n = 3); x = 5; is $n, 5, 'my \x = ($n = 3)' }
{ nine(my $n //= 3); is $n, 9, 'an argument to an `is rw` parameter' }
{ nine((my $n //= 3)); is $n, 9, 'the same in parentheses' }

{ .++ for my $n //= 3; is $n, 4, 'the source of a statement-modifier for' }
{ given my $n //= 3 { $_ = 5 }; is $n, 5, 'the topic of a given' }
{ if (my $n //= 3) > 2 { $n++ }; is $n, 4, 'in the condition of an if' }

{ my $c = \(my $n //= 3); $c[0] = 4; is $n, 4, 'an item of a Capture' }
{ my $p = (a => (my $n //= 3)); $p.value = 4; is $n, 4, 'the value of a Pair' }
{ my $p = (a => (my $n = 3)); $p.value = 4; is $n, 4, 'the value of a Pair, with =' }
{ my $l = ((my $n //= 3), 2); $l[0] = 7; is $n, 7, 'an item of a List' }

{ my @a := [(my $n //= 3),]; is $n, 3, 'the variable is visible after an array composer' }
{ is (my $n //= 3).VAR.name, '$n', '.VAR.name' }
{ my $n = 1; { (my $n //= 3)++ }; is $n, 1, 'an outer variable of that name is not touched' }

{ my $n = 1; { (my $n := my $q = 3); $n++ }; is $n, 1, 'nor by a binding declaration' }

# The operator has the precedence of an item assignment.
{ my $l = (my $n += 3, 4); is-deeply ($l, $n), ($(3, 4), 3), '(my $n += 3, 4) is a list' }
{ (my $n //= 3, 1)[0] = 5; is $n, 5, 'whose first item is the variable' }
{ my $n; ($n = 3, 1)[0] = 5; is $n, 5, 'as is that of ($n = 3, 1)' }
{ (my $n //= 3, my $m //= 4)[1] = 9; is "$n $m", '3 9', 'two declarations in a list' }
{ my $n += 1, my $m += 2; is "$n $m", '1 2', 'two declarations in a statement' }
{ my $n += my $m = 4, my $k = 5; is "$n $m $k", '4 4 5', 'a chained assignment' }
{ sub f { my $n += 3, 4 }; is-deeply f(), (3, 4), 'the list is what a routine answers' }
{ my $c = 0; my $n += $_, $c++ for 1, 2; is "$n $c", '3 2', 'under a statement-modifier for' }
{ my $c = 0; my @a ~= 3, $c++; is-deeply @a, ['3'], 'an array takes one item too' }
{ my @a ,= 3, 4; is @a[1..*], (3, 4), 'but ,= takes the list' }
{ my $l = (my $n += 1 ... 3); is-deeply ($l.list, $n), ((1, 2, 3), 1), 'my $n += 1 ... 3' }

# A loose word operator is not part of the source.
{ my $log = ''; my $n += 0 or $log = 'x'; is "$n $log", '0 x', 'my $n += 0 or ...' }
{ my $log = ''; my $n += 3 and $log = 'y'; is "$n $log", '3 y', 'my $n += 3 and ...' }
{ my $log = ''; my $n += 3 andthen $log = "z$_"; is "$n $log", '3 z3', 'my $n += 3 andthen ...' }
{ my $log = ''; my $n ||= 0 || 4 and $log = 'q'; is "$n $log", '4 q', 'my $n ||= 0 || 4 and ...' }
{ my $n += 0 or 5 for 1, 2; is $n, 0, 'under a statement-modifier for' }
{ my $n += 3 if 1; is $n, 3, 'under a statement-modifier if' }
{ my $n += $_ given 4; is $n, 4, 'under a statement-modifier given' }

throws-like '(constant c = 3)++', X::Multi::NoMatch, 'a constant has no container to step';
