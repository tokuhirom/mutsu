use Test;

# A plain `my` that repeats a parameter or a variable of its own scope is only a
# worry, and names the variable that is there: its type says nothing, and its
# initializer is an assignment.

plan 32;

sub result(Str $code) {
    my $value = try EVAL("no worries; $code").raku;
    $! ?? "died: {$!.message}" !! $value
}

my constant READONLY = 'died: Cannot assign to a readonly variable or a value';

# No initializer: the parameter keeps its value.
is result(q[sub f($x) { my $x; $x }; f(1)]), '1', 'my $x beside a parameter';
is result(q[sub f($x is copy) { my $x; $x++; $x }; f(1)]), '2', '... that is a copy';
is result(q[sub f($x is rw) { my $x; $x = 7 }; my $v = 1; f($v); $v]), '7', '... that is rw';
is result(q[sub f(@x) { my @x; @x.elems }; f([1, 2])]), '2', 'my @x beside a parameter';
is result(q[sub f(%x) { my %x; %x<a> }; f({ a => 3 })]), '3', 'my %x beside a parameter';
is result(q[sub f(:$x) { my $x; $x }; f(x => 4)]), '4', '... a named one';
is result(q[sub f($x) { my Int $x; $x }; f("a")]), '"a"', 'a type of the second declaration says nothing';
is result(q[sub f(int $x) { my int $x; $x }; f(5)]), '5', '... a native one either';
is result(q[-> $x { my $x; $x }(6)]), '6', 'a pointy block';
is result(q[class A { method m($x) { my $x; $x } }; A.m(8)]), '8', 'a method';
is result(q[sub f($x) { (my $x) }; f(9)]), '9', 'the declaration as a term';
is result(q[sub f($*x) { my $*x; $*x }; f(1)]), '1', 'a dynamic parameter';

# An initializer assigns.
is result(q[sub f($x) { my $x = 5; $x }; f(1)]), READONLY, 'an initializer writes the parameter';
is result(q[sub f($x) { my $x = 5; 1 }; f(1)]), READONLY, '... that nothing reads afterwards';
is result(q[sub f($*x) { my $*x = 5; $*x }; f(1)]), READONLY, '... a dynamic one';
is result(q[(1..3).map(-> $x { my $x = 3; $x }).List]), READONLY, '... of a block given to .map';
is result(q[sub f($x is copy) { my $x = 5; $x }; f(1)]), '5', '... a copy';
is result(q[sub f($x is rw) { my $x = 5; 1 }; my $v = 1; f($v); $v]), '5', '... and an rw one writes the caller';
is result(q[sub f(@x) { my @x = 5, 6; 1 }; my @v = 1; f(@v); @v]), '[5, 6]', '... as an array does';
is result(q[sub f(@x) { my @x = 5, 6; @x }; f((1, 2))]), '(5, 6)', 'a list is filled anew';
is result(q[sub f(%x) { my %x = b => 1; 1 }; my %v = a => 1; f(%v); %v]), '{:b(1)}', '... a hash';
is result(q[sub f($x is copy) { my $x += 5; $x }; f(1)]), '6', '+= starts from the value of the parameter';
is result(q[sub f($x) { my $x += 5; $x }; f(1)]), READONLY, '... which may be read-only';
is result(q[sub f($x) { my $x //= 5; $x }; f(1)]), '1', '//= writes no defined parameter';
is result(q[sub f($x) { my $x ||= 5; $x }; f(0)]), READONLY, '||= writes a false one';

# Two declarations of one scope.
is result(q[my $x = 1; my $x; $x]), '1', 'a second my $x keeps the value';
is result(q[my $x = 1; my &c = { $x }; my $x = 2; c()]), '2', 'a closure sees the one variable';
is result(q[my @x = 1, 2; my @x; @x]), '[1, 2]', 'my @x twice';
is result(q[my @x := (1, 2); my @x = 3; @x]), '(3,)', '... the first bound to a list';

# These make a variable of their own.
is result(q[sub f($x) { my $x := 5; $x }; f(1)]), '5', ':= binds';
is result(q[sub f(@x) { my @x[2]; @x.elems }; f([1, 2, 3])]), '2', 'a shape makes an array';
is result(q[sub f($x) { { my $x; $x // 'unset' } }; f(1)]), '"unset"', 'an inner block has its own';
