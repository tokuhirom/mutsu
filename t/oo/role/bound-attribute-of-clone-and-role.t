use Test;

# Attributes that are bound (`$!x := $v`) in a clone, `is rw` methods that do
# more than name an attribute, and typed attributes of a role mixed into a
# value (#25630).

plan 39;

my class Bound {
    has Int $.x is rw = 1;
    has $.y;
    method bind(Mu $v is rw) { $!x := $v; self }
    method bind-value { $!x := 5; self }
    method set($v) { $!x = $v }
}

# A clone has a container of its own, with the type of the bound one.
{
    my $v = 3;
    my $o = Bound.new.bind($v);
    my $c = $o.clone;
    $c.x = 'q';
    is $c.x, 'q', 'the clone goes by the type of the bound variable';
    is $v, 3, '... which keeps its value';
    is $o.x, 3, '... as does the original';
    my $d = $o.clone(x => 'twiddle');
    is $d.x, 'twiddle', '... and so does a twiddle';
    is $v, 3, '... which leaves the variable alone';
    my $e = $o.clone(y => 1);
    $e.set('w');
    is $e.x, 'w', '... and a store in a method';
}
{
    my class Plain { has $.x is rw; method bind($v is rw) { $!x := $v; self } }
    my Int $v = 3;
    my $c = Plain.new.bind($v).clone;
    throws-like { $c.x = 'q' }, X::TypeCheck::Assignment, 'a typed variable refuses in the clone too';
    throws-like { $c.clone(x => 'q') }, X::TypeCheck::Assignment, '... and in a clone of that';
    $c.x = 4;
    is $c.x, 4, '... which takes an Int';
    is $v, 3, '... without the variable';
    my $w is default(8) = 3;
    my $d = Plain.new.bind($w).clone;
    $d.x = Nil;
    is $d.x, 8, 'the default of the variable';
}
{
    my $c = Bound.new.bind-value.clone;
    is $c.x, 5, 'an attribute bound to a value';
    dies-ok { $c.x = 6 }, '... has no container in the clone';
    dies-ok { $c.set(6) }, '... for a method either';
    dies-ok { $c.clone(x => 6) }, '... or a twiddle';
    is $c.x, 5, '... and keeps the value';
}

# `$o.m = v` runs the method once, with its arguments.
{
    my class Counting {
        has $!x;
        has @!seen;
        has $.n = 0;
        method m is rw { $!n++; $!x }
        method k($k) is rw { @!seen.push($k); $!x }
        method bad is rw { die 'no'; $!x }
        method x { $!x }
        method seen { @!seen }
    }
    my $o = Counting.new;
    $o.m = 4;
    is $o.n, 1, 'the method runs';
    is $o.x, 4, '... and its attribute is stored';
    $o.m = 5;
    is $o.n, 2, '... for each assignment';
    $o.k(3) = 6;
    is-deeply $o.seen, [3], 'a method with an argument';
    is $o.x, 6, '... stores too';
    throws-like { $o.bad = 7 }, X::AdHoc, message => 'no', 'an exception of the method';
    is $o.x, 6, '... stops the assignment';
}

# The `:D` / `:U` of an attribute that a role brings to a value.
{
    my role Defined { has Int:D $.x is rw = 1; method set($v) { $!x = $v } }
    my $o = 5 but Defined;
    throws-like { $o.x = Nil }, X::TypeCheck::Assignment, 'Nil';
    throws-like { $o.x = Int }, X::TypeCheck::Assignment, 'a type object';
    throws-like { $o.set(Nil) }, X::TypeCheck::Assignment, 'Nil in a method';
    throws-like { $o.set(Int) }, X::TypeCheck::Assignment, 'a type object in a method';
    throws-like { my $r := $o.x; $r = Nil }, X::TypeCheck::Assignment, 'Nil through another name';
    is $o.x, 1, 'the attribute keeps its value';
    $o.x = 7;
    is $o.x, 7, '... until a defined one comes';
    is $o.x.VAR.of.^name, 'Int:D', 'the type of its container';
    my role Undefined { has Int:U $.x is rw = Int }
    my $u = 5 but Undefined;
    throws-like { $u.x = 3 }, X::TypeCheck::Assignment, 'a value for a :U type';
}

# An attribute bound to a value has no container to assign to, whatever the
# `is rw` method that names it takes.
{
    my class Bound {
        has $.x = 1;
        has @.seen;
        method k($k) is rw { @!seen.push($k); $!x }
        method bv { $!x := 5; self }
    }
    my $o = Bound.new.bv;
    my $c = $o.clone;
    throws-like { $c.k(1) = 17 }, X::Assignment::RO, 'assigning through a clone';
    is "$c.x() $o.x()", '5 5', '... changes neither object';
    throws-like { $o.k(2) = 17 }, X::Assignment::RO, 'assigning through the original';
    is-deeply $o.seen, [2], 'the method runs once for each assignment';
    throws-like { $o.k(3) += 1 }, X::Assignment::RO, 'an assignment with an operator';
    is-deeply $o.seen, [2, 3], '... runs it once as well';
    is $o.x, 5, 'the value stays';
}
