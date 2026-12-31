use Test;

# Method calls on a value with one plain role mixed in (#25721). The answer of
# a call is remembered per role and method, so each call runs many times, on
# several values of the role, and beside what must not be remembered.

plan 50;

role R {
    has $.a = 3;
    has $.name is rw = 'n';
    has @.l = 1, 2;
    method k { 7 }
    method ga { $!a }
    method me { self }
    method set($v) { $!a = $v }
    method inc { $!a++ }
    method pre { ++$!a }
    method add($x) { $!a + $x }
    method pick2($x) { if $x > 1 { $!a + $x } else { 0 } }
    method text { "a$!a" ~ self.k }
    method calls { self.add(10) + self.a }
    method ret($x) { return $x if $x; 5 }
    method local { my $y = $!a * 2; $y + 1 }
    method typed(Int $x) { $x + 1 }
    method two(Int $x --> Str) { "x$x" }
    method count { @!l.elems + $!a }
    method cls { ::?CLASS.^name }
    method block { (1, 2).map({ $_ + $!a }).sum }
}

sub many(&code) { my $last; $last = code() for ^50; $last }

{
    my $x = 5 but R;
    is many({ $x.a }), 3, 'accessor';
    is many({ $x.k }), 7, 'constant body';
    is many({ $x.ga }), 3, 'body reading an attribute';
    is many({ $x.me.k }), 7, 'self keeps the role';
    is many({ $x.me + 1 }), 6, 'self is the value';
    is many({ $x.add(4) }), 7, 'body with an argument';
    is many({ $x.pick2(4) ~ $x.pick2(1) }), '70', 'body with a branch';
    is many({ $x.text }), 'a37', 'interpolation and a call of self';
    is many({ $x.calls }), 16, 'two calls of self';
    is many({ $x.ret(0) ~ $x.ret(9) }), '59', 'return';
    is many({ $x.local }), 7, 'a variable of the body';
    is many({ $x.two(3) }), 'x3', 'a return type';
    is many({ $x.count }), 5, 'an array attribute';
    is many({ $x.block }), 9, 'a closure in the body';
    is many({ $x.l.elems }), 2, 'accessor of an array';
    is many({ $x.abs }), 5, 'a built-in method';
    is many({ $x.cls }), 'Int+{R}', '::?CLASS';
}

{
    my $x = 1 but R;
    my $y = 2 but R;
    for ^50 { $x.set($_); $y.inc }
    is $x.a, 49, 'a stored attribute is read back';
    is $x.ga, 49, '... by the body too';
    is $y.a, 53, 'each value has its own attributes';
    is many({ $y.pre }), 103, 'a pre-increment answers the new value';
    is $y.inc, 103, 'a post-increment answers the old value';
    $x.name = 'other';
    is many({ $x.name ~ $y.name }), 'othern', 'an rw accessor stores in one value';
    my $z = 8 but R;
    is many({ ($z.a, (7 but R).a).join(',') }), '3,3', 'a new value starts afresh';
}

{
    my $x = 5 but R;
    for ^50 { try $x.typed('a') }
    throws-like { $x.typed('a') }, X::TypeCheck::Binding::Parameter, 'an argument is checked';
    is many({ $x.typed(2) }), 3, '... and a good one still taken';
    throws-like { $x.add }, Exception, 'a missing argument';
    throws-like { $x.k(1) }, Exception, 'one argument too many';
    throws-like { for ^50 { $x.nope } }, X::Method::NotFound, 'no such method';
    is many({ $x.?nope // 'none' }), 'none', '... and .? answers Nil';
    is many({ $x.?k }), 7, '.? finds the role method';
}

{
    my $s = 'ab c' but R;
    is many({ $s.chars }), 4, 'Str.chars';
    is many({ $s.uc }), 'AB C', 'Str.uc';
    is many({ $s.k }), 7, 'the role method on a Str';
    my $l = [1, 2, 3] but R;
    is many({ $l.elems }), 3, 'Array.elems';
    $l.push(4);
    is $l.elems, 4, '... after a push';
    is many({ $l.add(1) }), 4, 'the role method on an Array';
    sub f { 1 }
    my $c = &f but R;
    is many({ $c.a }), 3, 'the accessor on a routine';
}

{
    role C { method chars { 99 } }
    my $s = 'abc' but C;
    is many({ $s.chars }), 99, 'a role method hides a built-in one';
    role A { method k { 'A' } }
    role B { method k { 'B' ~ callsame } }
    my $two = (5 but A) but B;
    is many({ $two.k }), 'BA', 'two roles: callsame reaches the older one';
    role P[$v] { method k { $v } }
    is many({ (1 but P[4]).k ~ (1 but P[5]).k }), '45', 'a role with an argument';
    role M { multi method k(Int $x) { 'I' }; multi method k(Str $x) { 'S' } }
    my $m = 5 but M;
    is many({ $m.k(1) ~ $m.k('a') }), 'IS', 'a multi method';
    role Body { my $n = 0; method k { ++$n } }
    my $b = 5 but Body;
    is many({ $b.k }), 50, 'a variable of the role body';
}

{
    role Same { method k { 1 } }
    my $x = 5 but Same;
    many({ $x.k });
    { my role Same { method k { 2 } }; is many({ (5 but Same).k }), 2, 'another role of the same name' }
    is many({ $x.k }), 1, '... beside the first';
}

{
    my $answers = '';
    for (5 but R), (6 but role { method k { 'other' } }), 'x' but R {
        $answers ~= .k;
    }
    is $answers, '7other7', 'one call site, several roles';
}

# `add` and `remove` are names the full path looks at first.
{
    my role Keeper { method add($x) { $x + 1 }; method remove($x) { $x - 1 } }
    my role Bare { method k { 1 } }
    my $x = 5 but Keeper;
    is many({ $x.add(2) }), 3, 'add of a role';
    is many({ $x.remove(2) }), 1, 'remove of a role';
    my $set = SetHash.new('a') but Keeper;
    is many({ $set.add(2) }), 3, 'on a SetHash';
    my $plain = 5 but Bare;
    is many({ try { $plain.add(2) }; $!.^name }), 'X::Method::NotFound', 'a role without it';
}
