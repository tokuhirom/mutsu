use Test;

# A routine or closure stores into an outer variable of a coercion type: the
# value is converted, whichever way the assignment is written.

plan 15;

{
    my Int() $v = 2;
    sub append { $v ~= "1" }
    append;
    is-deeply $v, 21, '~= in a sub';
    sub smaller { $v min= "1" }
    smaller;
    is-deeply $v, 1, "min= in a sub";
    my &closure = { $v ~= "3" };
    closure;
    is-deeply $v, 13, '~= in a closure';
}
{
    my Str() $v = "a";
    sub add { $v = 1; $v += 1 }
    add;
    is-deeply $v, "2", '+= gives a Str';
}
{
    my Int() $v = 2;
    sub bad { $v ~= "a" }
    throws-like { bad }, X::Str::Numeric, 'a result that does not convert';
}

# The Failure of a conversion is stored.
{
    my Int() $v = 2;
    sub statement { $v = "abc"; 1 }
    lives-ok { statement }, 'a statement';
    isa-ok $v, Failure, 'stores the Failure';
    $v.so;
}
{
    my Int() $v = 2;
    my &closure = { $v = "abc"; 1 };
    lives-ok { closure }, 'a statement in a closure';
    isa-ok $v, Failure, 'stores the Failure';
    $v.so;
}
{
    my Int() $v = 2;
    sub part { 1 && ($v = "abc"); 1 }
    lives-ok { part }, 'a part of an expression';
    isa-ok $v, Failure, 'stores the Failure';
    $v.so;
}

# In a `try`, an operator that fails leaves the variable alone.
{
    my $v = 5;
    sub divide { try { $v div= 0; 1 } }
    divide;
    is-deeply $v, 5, 'div= in a sub';
    my $s = "q";
    try { my $c = { $s += "3" }; $c() };
    is-deeply $s, "q", '+= in a closure';
    try { for $v { $_ div= 0 } };
    is-deeply $v, 5, 'div= on a topic';
    sub outside { $v div= 0; 1 }
    try { outside };
    isa-ok $v, Failure, 'a sub outside the try stores the Failure';
    $v.so;
}
