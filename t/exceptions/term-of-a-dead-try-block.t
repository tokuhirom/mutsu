use Test;

# A `try` block that declares `\e` is a scope of its own, and a store to the
# enclosing `\e` asks that one whether it takes a value (#25651).

plan 18;

my $refused = / 'Cannot modify an immutable' | 'Cannot resolve caller' | 'Cannot assign to' /;

{
    sub fo(\e) {
        my &c = { try { my \e = 7; die }; die 'out' };
        try c();
        e
    }
    my $x = 5;
    is fo($x), 5, 'a term after a block that died twice';
    is $x, 5, "... and the caller's variable";
}
{
    sub fo(\e) { my &c = { try { my \e = 7 }; e[0] = 9; e }; c() }
    my $x = [1];
    is-deeply fo($x), [9], 'an element store after a try block';
    is-deeply $x, [9], "... reaches the caller's array";
}
{
    sub fo(\e) { my &c = { try { my \e = 7 }; e[0]++; e }; c() }
    is-deeply fo([1]), [2], 'an element increment after a try block';
}
{
    sub fo(\e) { sub c { { my \e = $ = 7 }; e++; e }; c() }
    throws-like { fo(5) }, Exception, message => $refused, 'e++ in a sub refuses a value';
    my $x = 5;
    is fo($x), 6, '... and takes a variable';
    is $x, 6, "... which is the caller's";
}
{
    sub fo(\e) { my &c = { { my \e = $ = 7 }; e = 9; e }; c() }
    throws-like { fo(Any) }, Exception, 'a term that holds Any refuses a store';
    my $x;
    is fo($x), 9, '... and one bound to an empty variable takes it';
}
{
    my \e = 5;
    is EVAL(q[try { my \e = 9 }; e]), 5, 'a try block in an EVAL';
    is e, 5, '... and the term outside';
    my $e = 6;
    is EVAL(q[try { my $e = 9 }; $e]), 6, 'the same with a variable';
    is $e, 6, '... and the variable outside';
}
{
    my @a;
    my \s = (@a[1] := my $v);
    @a[1] = 8;
    is $v, 8, 'an element bound to a variable a term shares';
    s = 4;
    is $v, 4, '... which the term writes, too';
    my %h;
    my \t = (%h<a> := $v);
    t = 5;
    is-deeply %h, {a => 5}, 'the same with a hash element';
    throws-like { my \u = (@a[2] := 3); u = 4 }, Exception, message => $refused,
        'a term of an element bound to a value refuses a store';
}
