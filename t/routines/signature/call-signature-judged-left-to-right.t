use Test;

# Which calls are compile errors: an `only` sub's parameters are judged from
# left to right, up to the first one that only the binder can judge (#23872).

my @refused = q:to/END/.lines;
sub f(Int $a, Int:D $x) {}; f("a", 3)
sub f($x where 3, Int $y) {}; f(3,"a")
sub f(3) {}; f("a")
sub f(3, Int $x) {}; f(3)
sub f([$a]) {}; f(1)
sub f(($a, $b), Int $x) {}; f(1, "a")
sub f(::T $a, Int $b) {}; f(1, "a")
sub f(::T $a) {}; f()
sub f(Int $a, :$k) {}; f("a")
sub f(Int $a, :$j, :$k!) {}; f(1)
sub f(Int $a, :$k!, :$j = 4) {}; f(1)
sub f($a, :$j, :$k) {}; f(1, 2, 3, 4)
sub f(Int $a, :$j = 4, :$k!) {}; f("a")
sub f(int $a) {}; f("a")
sub f(Int @a) {}; f(1)
sub f(Array[Int] $a) {}; f(1)
sub f(Int $a, Str $b) {}; f("a", Cool)
multi f(Str() $a) {}; f(1, 2)
multi f(Str(Int) $a) {}; f(1.5)
multi f(3) {}; f("a")
multi f([$a]) {}; f(3)
multi f(::T $a) {}; f(3, 4)
multi f(Int $a is rw) {}; f("a")
END

my @bound = q:to/END/.lines;
sub f(Str() $x, Int $y) {}; f("a","b")
sub f(Int:D $a, Int $x) {}; f(3,"b")
sub f(Int:D $a, Int $x) {}; f(3)
sub f(Str() $a, Int $x) {}; f()
sub f(&a, Int $x) {}; f("a", 3)
sub f(Int $a is rw, Int $b) {}; f(3, "a")
sub f(int $a) {}; f(1, 2)
sub f(::T $a, T $b) {}; f(1, "a")
sub f(Int $a, :$k) {}; f(1,2)
sub f(Int $a, Int $b = 3) {}; f(1, "a")
sub f(Int $a, Str $b) {}; f(Cool, 1)
multi f(Str() $a, Int $b) {}; f(1, "a")
multi f(Str() $a) {}; multi f(Int $a, Int $b) {}; f(1, "a")
multi f(Int $a, :$k!) {}; f(1)
sub f($a) {}; f(Junction)
sub f(Int $a) {}; f(Junction)
sub f(Int $a, :$j = 4, :$k!) {}; f(1)
sub f($a, :$j, :$k) {}; f(1, 2, 3)
sub f($a, :$j = 4) {}; f(1, 2, 3)
multi f($a) {}; f(Junction)
END

plan @refused + @bound;

our $ran;
for flat @refused.map({ $_ => False }), @bound.map({ $_ => True }) -> $case {
    my ($declared, $call) = $case.key.split(/ '; ' <?before 'f(' <-[{]>* $> /);
    $ran = False;
    try EVAL $declared ~ '; $ran = True; ' ~ $call;
    is $ran, $case.value, "$case.key() is judged {$case.value ?? 'as it runs' !! 'at compile time'}";
}
