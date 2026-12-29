use Test;

# A method's `int @x`: a native array bound as it is, on every call.

plan 12;

class K {
    method at(int @x, $i) { @x[$i] }
    method set(int @x, $i, $v) { @x[$i] = $v; @x[$i] }
    method push(int @x, $v) { @x.push($v); @x.elems }
    method num(num @x) { @x[0] + 1 }
    method str(str @x) { @x.join('-') }
    method both(int @x, Int @y) { @x[0] + @y[0] }
    method again(int @x, $n) { $n ?? self.again(@x, $n - 1) !! @x.sum }
}
my $k = K.new;
my int @n = 1, 2, 3;
my Int @i = 4, 5;
my @u = 1, 2;
is (^3).map({ $k.at(@n, $_) }).join(' '), '1 2 3', 'elements are read';
is $k.set(@n, 0, 9), 9, 'an element is stored';
is @n[0], 9, "into the caller's array";
throws-like { $k.set(@n, 0, "a") }, Exception, 'only of the native type';
is $k.push(@n, 7), 4, 'a push';
is @n.join(' '), '9 2 3 7', "reaches the caller's array";
throws-like { $k.at(@i, 0) }, X::TypeCheck::Binding::Parameter, 'an Int array is refused';
throws-like { $k.at(@u, 0) }, X::TypeCheck::Binding::Parameter, 'an untyped array is refused';
my num @f = 1e0, 2e0;
is $k.num(@f), 2, 'a num array';
my str @s = 'a', 'b';
is $k.str(@s), 'a-b', 'a str array';
is $k.both(@n, @i), 13, 'two typed arrays';
is $k.again(@n, 3), 21, 'passed on by the method itself';
