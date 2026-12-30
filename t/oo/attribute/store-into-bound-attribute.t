use Test;

# An attribute bound with `$!x := ...` is stored to by the rules of the
# container it holds: that one's type, `where` clause and default (#25598).

plan 47;

class Typed    { has Int $.x is rw = 1 }
class Bounded  { has Int $.x is rw where * < 9 = 1 }
class Untyped  { has $.x is rw; method b(\v) { $!x := v; self }; method s(\v) { $!x = v } }
class Declared {
    has Int $.x is rw is default(9);
    method b(\v) { $!x := v; self }
    method s(\v) { $!x = v }
    method p(\v) { $.x = v }
    method c(\v) { my &f = { $!x = v }; f() }
    method append(\v) { $!x ~= v }
    method topic(\v) { $_ = v given $!x }
    method pair(\v) { ($!x, my $y) = v, 2 }
}

{
    my $a = Typed.new;
    my $b = Untyped.new.b($a.x);
    $b.x = 5;
    is $a.x, 5, 'a store reaches the attribute of another object';
    throws-like { $b.x = "s" }, X::TypeCheck::Assignment, 'which refuses by its type';
    throws-like { $b.s("s") }, X::TypeCheck::Assignment, '... a store by a method too';
    is $a.x, 5, '... and keeps its value';
    $b.x = Nil;
    ok $a.x === Int, 'Nil resets it to its type object';
    $b.x = 3;
    $b.s(Nil);
    ok $a.x === Int, '... from a method too';
}

{
    my $a = Bounded.new;
    my $b = Untyped.new.b($a.x);
    $b.x = 5;
    is $a.x, 5, 'a where clause accepts';
    throws-like { $b.x = 10 }, X::TypeCheck::Assignment, 'a where clause refuses';
    throws-like { $b.s(10) }, X::TypeCheck::Assignment, '... in a method too';
    is $a.x, 5, '... and the value stays';
}

{
    my $v = 1;
    my $o = Declared.new.b($v);
    $o.x = "s";
    is $v, "s", 'an untyped variable takes what the declaration would refuse';
    $o.x = Nil;
    ok $v === Any, 'Nil resets it to Any, not to the default of the attribute';
    $o.s("t");
    is $v, "t", 'a store by a method';
    $o.s(Nil);
    ok $v === Any, '... of Nil';
    $o.p("u");
    is $v, "u", 'a store through $.x';
    $o.p(Nil);
    ok $v === Any, '... of Nil';
    $o.c("w");
    is $v, "w", 'a store by a closure';
    $o.append("!");
    is $v, "w!", '~=';
    $o.topic("q");
    is $v, "q", 'a store through the topic';
    $o.pair("r");
    is $v, "r", 'a list assignment';
    $o.x ~= "k";
    is $v, "rk", '~= through the accessor';
    sub f($p is rw) { $p = "rw" }
    f($o.x);
    is $v, "rw", 'an rw parameter';
    $_ = "for" for $o.x;
    is $v, "for", 'a loop over the accessor';
    my $m = "x";
    $o."$m"() = "m";
    is $v, "m", 'an accessor named at run time';
    $v = 5;
    is $o.x, 5, 'the attribute reads the variable';
}

class Broad { has Cool $!x; method b(\v) { $!x := v; self }; method s(\v) { $!x = v } }

{
    my Str $v = "a";
    my $o = Broad.new.b($v);
    $o.s("b");
    is $v, "b", 'a Str variable in a Cool attribute takes a Str';
    throws-like { $o.s(5) }, X::TypeCheck::Assignment, '... and no Int';
    $o.s(Nil);
    ok $v === Str, '... and Nil resets it to Str';
}

{
    my @a = 1, 2;
    my %h = k => 1;
    Declared.new.b(@a[0]).x = "s";
    is-deeply @a, ["s", 2], 'an element of an array';
    Declared.new.b(%h<k>).x = "s";
    is-deeply %h, {k => "s"}, 'an element of a hash';
}

{
    my $o = Declared.new;
    $o.x = 4;
    throws-like { $o.x = "s" }, X::TypeCheck::Assignment, 'an attribute that is not bound goes by its declaration';
    throws-like { $o.s("s") }, X::TypeCheck::Assignment, '... in a method too';
    my $r := $o.x;
    throws-like { $o.x = "s" }, X::TypeCheck::Assignment, '... and with its container handed out';
    throws-like { $o.s("s") }, X::TypeCheck::Assignment, '... in a method';
    $o.x = Nil;
    is $r, 9, 'Nil gives the declared default';
    $o.x = 5;
    $o.s(Nil);
    is $r, 9, '... in a method too';
}

class Parent { has $.x is rw; method b(\v) { $!x := v; self } }
class Child is Parent { has $.x is rw = 2 }
class Plain is Parent { method s(\v) { self.Parent::x = v } }

{
    my $v = 1;
    my $o = Child.new.b($v);
    $o.Parent::x = 6;
    is $v, 6, 'a qualified accessor stores in the container';
    is $o.x, 2, "... and not in the child's attribute";
    is $o.Parent::x, 6, '... and reads it';
    $o.Parent::x += 2;
    is $v, 8, '+= through a qualified accessor';
    $o.Parent::x = Nil;
    ok $v === Any, 'Nil through a qualified accessor';
}

{
    my $v = 1;
    my $o = Plain.new.b($v);
    $o.Parent::x = 6;
    is $v, 6, 'a qualified accessor of an inherited attribute';
    $o.s(7);
    is $v, 7, '... on self';
    is $o.x, 7, '... which the plain accessor reads';
}

class ToValue { has Int $.x is rw; method b { $!x := 5; self } }

{
    my $o = ToValue.new.b;
    throws-like { $o.ToValue::x = 7 }, X::Assignment::RO, 'an attribute bound to a value has no container';
    is $o.x, 5, '... and keeps the value';
}

{
    class Built { has Int $.x is rw; submethod BUILD(:$x is raw) { $!x := $x } }
    my $v = 1;
    Built.new(x => $v).x = "s";
    is $v, "s", 'an attribute bound in BUILD';
}
