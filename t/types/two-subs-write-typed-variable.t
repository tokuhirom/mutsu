use Test;

# Two routines that write one variable of a block share it, whatever its type
# is.

plan 34;

class Point { has $.x }
subset Positive of Int where * > 0;

{
    my Point $p = Point.new(x => 1);
    sub first { $p = Point.new(x => 2); 1 }
    sub second { $p = Point.new(x => 3); 1 }
    first;
    is $p.x, 2, 'a class: the first routine';
    second;
    is $p.x, 3, 'and the second one';
    throws-like { my $five = 5; sub third { $p = $five }; third }, X::TypeCheck::Assignment, 'the type is checked';
    is $p.x, 3, 'and the value stays';
    $p = Point.new(x => 4);
    sub reader { $p.x }
    is reader, 4, 'a routine reads what the block assigns';
}
{
    my Positive $n = 2;
    sub up { $n += 1; 1 }
    sub down { $n -= 5; 1 }
    up;
    is $n, 3, 'a subset';
    throws-like { down }, X::TypeCheck::Assignment, 'its where clause is checked';
    is $n, 3, 'and the value stays';
    up;
    is $n, 4, 'the next update starts from there';
}
{
    my Int() $n = 2;
    sub append-one { $n ~= "1" }
    append-one;
    is-deeply $n, 21, 'a coercion type';
    sub assign-seven { $n = "7"; 1 }
    assign-seven;
    is-deeply $n, 7, 'converts in each routine';
}
{
    my Cool $c is default(5) = 1;
    sub reset { $c = Nil; 1 }
    sub other { $c = 3; 1 }
    reset;
    is $c, 5, 'Nil brings the default back';
    other;
    is $c, 3, 'and another routine assigns';
}
for 1..2 -> $pass {
    my Point $p = Point.new(x => 0);
    sub step { $p = Point.new(x => $p.x + 1) }
    sub twice { step; step; $p.x }
    is twice, 2, "a loop body, pass $pass";
    is $p.x, 2, 'has a variable of its own';
}
sub outer {
    my Point $p = Point.new(x => 0);
    sub step { $p = Point.new(x => $p.x + 1) }
    sub twice { step; step; $p.x }
    twice;
    $p.x
}
is outer, 2, 'a routine';
is outer, 2, 'called again';
{
    my Point $p = Point.new(x => 1);
    my $alias := $p;
    sub change { $p = Point.new(x => 2); 1 }
    sub change-alias { $alias = Point.new(x => 3); 1 }
    change;
    is $alias.x, 2, 'a bound name sees the write';
    change-alias;
    is $p.x, 3, 'and writes too';
}
{
    my Callable $code = { 1 };
    sub replace { $code = { 2 }; 1 }
    sub call-it { $code() }
    replace;
    is call-it, 2, 'a variable that holds code';
}
{
    my Array $list;
    sub fill { $list[1] = 5; 1 }
    sub add { $list.push(6); 1 }
    fill;
    add;
    is $list.elems, 3, 'an undefined Array is made by one routine and extended by another';
}
{
    my Bool $flag = True;
    sub flip { $flag = !$flag }
    sub flips { flip; $flag }
    is flips, False, 'a Bool';
    is $flag, False, 'is one variable';
    my &closure = { $flag = !$flag };
    closure;
    is flips, False, 'a closure shares it';
}

# A sub in a block that updates the variable of the block.
{
    my Real $v = 1;
    sub f { $v ~= 1 }
    throws-like { f }, X::TypeCheck::Assignment, '`~=` in a sub checks the type', got => '11';
    is-deeply $v, 1, 'and leaves the variable alone';
}
{
    my Int $v = 1;
    sub f { $v x= 2 }
    sub g { $v += 2 }
    throws-like { f }, X::TypeCheck::Assignment, '`x=` in a sub checks the type';
    g;
    is-deeply $v, 3, 'an update of the right type is stored';
}
{
    my Int:D $v = 1;
    my $n;
    sub f { ($v, $n) = Nil, 1 }
    throws-like { f }, X::TypeCheck::Assignment, 'Nil in a list assignment to a `:D` variable';
    is-deeply $v, 1, 'and leaves that variable alone';
}
{
    my Int:D $v is default(4) = 1;
    my $n;
    sub f { ($v, $n) = Nil, 1 }
    f;
    is-deeply $v, 4, 'Nil resets it to its default';
}
{
    my Int $v = 1;
    my $n;
    sub f { ($v, $n) = Nil, 1 }
    f;
    is-deeply $v, Int, 'or to its type';
}
