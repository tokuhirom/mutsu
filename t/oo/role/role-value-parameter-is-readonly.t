use Test;

plan 24;

# A value parameter of a role is read-only in the role's methods (#25817).

my $refused = /'Cannot assign to a readonly variable'/;

{
    my role P[$k] {
        method assign { $k = 3; $k }
        method append { $k ~= 3; $k }
        method in-place { $k.=uc; $k }
        method temporary { temp $k = 3; $k }
        method in-closure { my $f = { $k = 3 }; $f(); $k }
        method in-sub { my sub f { $k = 3 }; f(); $k }
        method in-branch { if 1 { $k = 3 }; $k }
        method in-map { (^3).map({ $k = $_ }).eager }
        method closure { { $k = 3 } }
        method value { $k }
    }
    my class A does P['x'] { }
    throws-like { A.assign }, X::AdHoc, message => $refused, 'an assignment is refused';
    throws-like { A.append }, X::AdHoc, message => $refused, '... and one with an operator';
    throws-like { A.in-place }, X::AdHoc, message => $refused, '... and .=';
    nok (try A.temporary).defined, '... and temp';
    throws-like { A.in-closure }, X::AdHoc, message => $refused, '... and one in a closure';
    throws-like { A.in-sub }, X::AdHoc, message => $refused, '... and one in a sub';
    throws-like { A.in-branch }, X::AdHoc, message => $refused, '... and one in a branch';
    throws-like { A.in-map }, X::AdHoc, message => $refused, '... and one in a .map';
    is A.value, 'x', 'the parameter keeps its value';
    throws-like { P['x'].new.assign }, X::AdHoc, message => $refused, 'refused on the role itself';
    throws-like { (5 but P['x']).assign }, X::AdHoc, message => $refused, '... and mixed into a value';
}
{
    my role P[Int $k] {
        method post { $k++ }
        method pre { ++$k }
        method !hidden { $k-- }
        method private { self!hidden }
    }
    throws-like { P[1].new.post }, X::Multi::NoMatch, 'a step is refused';
    throws-like { P[1].new.pre }, X::Multi::NoMatch, '... before the variable';
    throws-like { P[1].new.private }, X::Multi::NoMatch, '... in a private method';
}
{
    my role P[$k = 5, :$n = 6] {
        method positional { $k = 3 }
        method named { $n = 3 }
    }
    my class A does P { }
    throws-like { A.positional }, X::AdHoc, message => $refused, 'a default is read-only';
    throws-like { A.named }, X::AdHoc, message => $refused, '... and a named parameter';
}
{
    my role P[$k] { submethod TWEAK { $k = 3 } }
    throws-like { P['x'].new }, X::AdHoc, message => $refused, 'refused in TWEAK';
}

# What may be written

{
    my role P[$k is copy, @a, %h, $item] {
        method copy { $k = 3; $k }
        method array { @a.push(3); @a.elems }
        method hash { %h<b> = 2; %h.elems }
        method element { $item[0] = 7; $item }
    }
    my $o = P['x', [1, 2], {a => 1}, [5, 6]].new;
    is $o.copy, 3, '`is copy` can be assigned to';
    is $o.array, 3, 'an array parameter can grow';
    is $o.hash, 2, '... and a hash one';
    is $o.element.join(' '), '7 6', '... and the array in a scalar one';
}
{
    my role P[$k] {
        method param($k is copy) { $k = 9; $k }
        method variable { my $v = $k; { my $k = 1; $k = 2; $v ~= $k }; $v ~ $k }
        method block { my @l; for 1..2 -> $k is copy { $k++; @l.push($k) }; "@l[] $k" }
    }
    my $o = P['x'].new;
    is $o.param(1), 9, 'a parameter of the method hides that of the role';
    is $o.variable, 'x2x', '... and a variable of a block';
    is $o.block, '2 3 x', '... and a parameter of a block';
}
