use Test;

# A method that only reads its declaring scope's lexicals runs on the lean
# method frame, which installs the capture as the fast binder does (#18274).

plan 7;

my $base = 3;
my $name = 'outer';
my @list = 1, 2, 3;

class C {
    method add($x) { $x + $base }
    method shadow($base) { $base * 2 }
    method name() { $name }
    method elems() { @list.elems }
    method typed(Int $x --> Int) { $x + $base }
}

my $c = C.new;
is $c.add(1), 4, 'reads a mainline scalar';
is $c.shadow(5), 10, 'a parameter shadows the captured name';
$name = 'changed';
is $c.name, 'changed', 'sees a later mainline assignment';
@list.push(4);
is $c.elems, 4, 'reads a mainline array';
is $c.typed(2), 5, 'a typed signature';

sub make($k) {
    my $v = $k * 10;
    my class L { method get() { $v } }
    L.new.get
}
is make(1), 10, "a routine's class reads its routine's lexical";
is make(2), 20, 'each entry of the routine has its own binding';
