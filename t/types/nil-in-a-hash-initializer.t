use Test;

# A `Nil` in what is assigned to a hash becomes what the hash's elements reset
# to, and every declaration checks its initializer's keys and values (#23288).

plan 45;

my $str = "b";

# A Nil value is the type object of the value type.
{
    my Int %h = a => Nil;
    is-deeply %h<a>, Int, 'one pair';
    my Int %i = a => Nil, b => 1;
    is-deeply %i<a>, Int, 'a list of pairs';
    my Int %j = "a", Nil, "b", 1;
    is-deeply %j<a>, Int, 'a key and its value';
    my Int %k = <a b>.map({ $_ => Nil });
    is-deeply %k<b>, Int, 'a Seq';
    my Int %l;
    %l = a => Nil;
    is-deeply %l<a>, Int, 'an assignment';
    my Int %m{Int} = 1 => Nil;
    is-deeply %m{1}, Int, 'an object hash';
    my Int() %n = a => Nil;
    is-deeply %n<a>, Int, 'a coercion type';
    my subset Pos of Int where * > 0;
    my Pos %o = a => Nil;
    is-deeply %o<a>, Pos, 'a subset';
    state Int %p = a => Nil;
    is-deeply %p<a>, Int, 'a state variable';
    our Int %q = a => Nil;
    is-deeply %q<a>, Int, 'an our variable';
}
throws-like { my Int:D %h = a => Nil }, X::TypeCheck::Assignment, 'a Nil is no Int:D';

# ... or the default.
{
    my %h is default(3);
    %h = a => Nil;
    is %h<a>, 3, 'the default of an untyped hash';
    my Int %i is default(3) = a => Nil, b => 1;
    is %i<a>, 3, 'the default of a typed hash';
    my %j is default(3) = a => Any, b => Nil;
    is-deeply (%j<a>, %j<b>), (Any, 3), 'an Any is a value';
    state Int %k is default(3) = a => Nil;
    is %k<a>, 3, 'the default of a state variable';
    is (my Int %l is default(3) = a => Nil)<a>, 3, 'a declaration in an expression';
    {
        my %h = a => Nil;
        is-deeply %h<a>, Any, 'not that of an outer variable with the same name';
    }
}
{
    my Int %x;
    sub fill(%h) { %h = a => Nil }
    fill(%x);
    is-deeply %x<a>, Int, 'a parameter takes it from the hash it is bound to';
}

# Checks.
throws-like { state Int %h = a => $str }, X::TypeCheck::Assignment, 'a state variable is checked';
throws-like { my Int %h is default(3) = a => $str }, X::TypeCheck::Assignment, '... and one with a default';
throws-like { our Int %h is default(3) = a => $str }, X::TypeCheck::Assignment, '... an our one';
throws-like { state Int %h is default(3) = a => $str }, X::TypeCheck::Assignment, '... a state one';
throws-like { my %h{Int} is default(3) = "a" => 1 }, X::TypeCheck::Binding, 'a key with a default';
throws-like { state %h{Int} = "a" => 1 }, X::TypeCheck::Binding, 'a key of a state variable';
{
    my Int() %h is default(3) = a => "5";
    is-deeply %h<a>, 5, 'a coercion type coerces';
    is %h<z>, 3, '... and the default stays';
}
{
    sub f { state Int %h{Int} = 1 => 2; %h{1}++; %h }
    f;
    is-deeply f.pairs.head, (1 => 4), 'a state object hash keeps its keys and values';
}

# Hash.new and push.
is-deeply Hash[Int].new((a => Nil))<a>, Int, 'Hash[Int].new';
throws-like { Hash[Int].new((a => Nil, b => "x")) }, X::TypeCheck::Assignment, '... checks the other values';
{
    my %h;
    %h.push("a" => Nil);
    is-deeply %h<a>, Any, 'push';
    %h.push("a" => 1);
    is-deeply %h<a>.List, (Any, 1), '... twice';
    my Int %i;
    %i.push("a" => Nil);
    is-deeply %i<a>, Int, 'push into a typed hash';
    my %j is default(3);
    %j.append("a" => Nil);
    is %j<a>, 3, 'append into a hash with a default';
}

# The default outlives an assignment to a hash that a closure captures.
{
    my %h is default(42) = a => 1;
    my $read = { %h<zz> };
    is $read(), 42, 'a captured hash keeps the default of its declaration';
    %h = b => 2;
    is $read(), 42, '... and keeps it over an assignment';
    is-deeply %h<b>, 2, '... which stores the new contents';
}

# A default of Nil keeps the Nil.
{
    my %h is default(Nil) = a => Nil;
    ok %h<a> === Nil, 'is default(Nil) keeps a Nil of the initializer';
    %h = a => Nil, b => Nil;
    ok %h<b> === Nil, '... and of an assignment';
}

# Anonymous hashes and arrays of one expression are separate containers.
{
    my @h = (my % is default(42)),
            (my % is default(42) = o => 768),
            (my % is default(Nil)),
            (my Int %{Str:D} is default(7));
    is @h[0]<o>, 42, 'an anonymous hash before one with an initializer';
    is @h[1]<o>, 768, '... the one with the initializer';
    ok @h[2]<o> === Nil, '... one after it';
    is @h[3]<o>, 7, '... and a typed one';
    @h[0]<o>++;
    is @h.map(*.elems).join(','), '1,1,0,0', '... none shares its elements';
    my @a = (my @ is default(3)), (my @ is default(4) = 1, 2), (my @ is default(5));
    is @a.map(*[5]).join(','), '3,4,5', 'anonymous arrays keep their own defaults';
    is @a.map(*.elems).join(','), '0,2,0', '... and elements';
}
