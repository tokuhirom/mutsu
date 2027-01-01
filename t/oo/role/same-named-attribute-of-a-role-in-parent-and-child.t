use Test;

# A parent and a child may both have an attribute of one name, declared or
# composed from the same role. Each has its own copy, type and default (#25973).

plan 14;

role R {
    has $!v = 1;
    has @!l = 1;
    method maker { -> { $!v++; $!v } }
    method pusher { -> { @!l.push: 2 } }
}
class P does R { method pv { $!v }; method pl { @!l } }
class C is P does R {
    method cv { $!v }
    method cl { @!l }
    method run(&f) { f() }
}

{
    my $o = C.new;
    $o.run($o.maker);
    is $o.cv, 2, "the child's closure, called by a method of the child, writes the child's copy";
    is $o.pv, 1, "and not the parent's";
    $o.maker.();
    is $o.cv, 3, 'called outside of any method';
    is $o.pv, 1, 'it still leaves the parent alone';
}
{
    my $o = C.new;
    $o.run($o.P::maker);
    is $o.cv, 1, "the parent's closure leaves the child's copy alone";
    is $o.pv, 2, "and writes the parent's";
}
{
    my $o = C.new;
    $o.pusher.();
    is-deeply $o.cl, [1, 2], 'an array attribute of the child';
    is-deeply $o.pl, [1], 'an array attribute of the parent';
}

class TypedParent { has Int $.v is rw = 1 }
class Untyped is TypedParent { has $.v is rw = 2 }
class Retyped is TypedParent { has Str $.v is rw = 'a' }
{
    my $r := Untyped.new.v;
    lives-ok { $r = 't' }, "the container of an untyped attribute does not take the parent's type";
    is $r, 't', 'and holds the value';
    sub set($x is rw) { $x = 'u'; $x }
    is set(Untyped.new.v), 'u', 'as an argument of an is rw parameter';
}
{
    my $r := Retyped.new.v;
    $r = 't';
    is $r, 't', "a typed attribute checks its own type";
    throws-like { $r = 5 }, X::TypeCheck::Assignment, 'and refuses another';
}
{
    my $r := TypedParent.new.v;
    throws-like { $r = 't' }, X::TypeCheck::Assignment, "the parent's own container keeps its type";
}
