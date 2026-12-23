use Test;

# `$x := SOURCE` on a variable declared earlier binds the container SOURCE
# names, whether SOURCE is in parentheses, is a declaration, or is the tail of a
# block (#23236).

plan 37;

# parentheses and declarations
{ my $x; $x := (my $q = 5); $q = 9; is "$q $x", '9 9', 'a declaration in parentheses'; }
{ my $x; $x := (my $q = 5); $x++; is "$q $x", '6 6', 'and written through the target'; }
{ my $s = 5; my $x; $x := ($s); $x = 9; is $s, 9, 'a variable in parentheses'; }
{ my $s = 5; my $x; $x := (($s)); $x = 9; is $s, 9, 'in two pairs of parentheses'; }
{ my %h = k => 5; my $x; $x := (%h<k>); $x = 9; is %h<k>, 9, 'an element in parentheses'; }
{ my $x; $x := (state $q = 5); $q = 9; is $x, 9, 'a state declaration'; }
{ my $x; $x := (our $qq = 5); $qq = 9; is $x, 9, 'an our declaration'; }
{ my $x; $x := (my Int $q = 5); throws-like { $x = 'a' }, X::TypeCheck::Assignment, 'a typed declaration'; }
{ my $x; { $x := (my $q = 5); $x = 6 }; is $x, 6, 'from an inner block'; }
{ my $x; sub f { $x := (my $q = 5); { $q = 7 }() }; f; is $x, 7, 'from a routine'; }
{ my @c; my $x; for 1..3 { $x := (my $q = $_); @c.push({ $q++ }) }; $x = 10; is @c.map({ $_() }).join(' '), '1 2 10', 'a fresh variable on each turn'; }
{ my $x; $x := (my @q = 5, 6); @q.push(7); is $x.elems, 3, 'an array declaration'; }

# the expression form
{ my $x; my $y; $y := ($x := (my $q = 5)); $x = 9; is "$x $q $y", '9 9 9', 'a bind inside a bind'; }
{ my $x; if ($x := (my $q = 5)) { $q = 9 }; is $x, 9, 'a bind as a condition'; }
{ my $x; if ($x := my $q = 5) { $q = 9 }; is $x, 9, 'without inner parentheses'; }

# an accessor, an attribute, an element as the target
{ my class C { has $.a is rw = 5 }; my $c = C.new; my $x; $x := $c.a; $x = 6; is $c.a, 6, 'an rw accessor'; }
{ my class C { has $.a is rw = 5 }; my $c = C.new; my $x; $x := ($c.a); $x = 6; is $c.a, 6, 'an rw accessor in parentheses'; }
{ my class C { has $!a; method m { $!a := (my $q = 5); $q = 9; $!a } }; is C.new.m, 9, 'an attribute target'; }
{ my @a; @a[0] := (my $q = 5); $q = 9; is @a[0], 9, 'an array element target'; }
{ my %h; %h<k> := (my $q = 5); $q = 9; is %h<k>, 9, 'a hash element target'; }

# the tail of a block
{ my $x; $x := do { my $q = 5; $q }; $x = 9; is $x, 9, 'a variable of a do block'; }
{ my $x := do { my $q = 5; $q }; $x = 9; is $x, 9, 'bound by a declaration'; }
{ my $x; $x := do { my $q = 5 }; $x = 9; is $x, 9, 'a declaration as the tail'; }
{ my $s = 5; my $x; $x := do { $s++; $s }; $x = 9; is $s, 9, 'an outer variable as the tail'; }
{ my %h = k => 5; my $x; $x := do { %h<j> = 1; %h<k> }; $x = 9; is %h<k>, 9, 'an element as the tail'; }
{ my $s = 5; my $x; $x := do if $s { $s }; $x = 9; is $s, 9, 'a do if'; }
{ my $s = 5; my $x; $x := do { if !$s { 1 } else { $s } }; $x = 9; is $s, 9, 'an if as the tail'; }
{ my $s = 5; my $x; $x := do { { $s } }; $x = 9; is $s, 9, 'a nested block'; }
{ my @c; for 1..3 { my $x; $x := do { my $q = $_; $q }; @c.push({ $x++ }) }; @c[0](); is @c.map({ $_() }).join(' '), '2 2 3', 'a fresh variable on each run'; }
{ my $x; $x := do { 5 }; dies-ok { $x = 9 }, 'a value as the tail stays a value'; }
{ my $x; $x := (5); dies-ok { $x = 9 }, 'a value in parentheses stays a value'; }

# an anonymous scalar
{ my $x; $x := (my $ = 7); $x++; is $x, 8, 'an anonymous scalar in parentheses'; }
{ my $x := my $ = 7; $x++; is $x, 8, 'an anonymous scalar in a declaration'; }
{ my $s = 5; my $x := $s; $x := (my $ = $x); $x++; is "$s $x", '5 6', 'it is a copy of what it is given'; }
{ my @a; @a[0] := my $ = 7; @a[0]++; is @a[0], 8, 'bound to an element'; }
{ my $x = (my $ = 7); $x++; is $x, 8, 'assigned'; }
{ sub f($p is rw) { $p++; $p }; is f(my $ = 7), 8, 'passed to an rw parameter'; }
