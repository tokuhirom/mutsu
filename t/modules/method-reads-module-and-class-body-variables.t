use Test;
use lib $?FILE.IO.parent(2).add('lib');
use CapturedByMethods;

# Methods of a module's class that read the module's own variables and those
# of the class body, called from a file with variables of the same names.

plan 22;

my constant N = 200;
my $q = 1000;
my %h = a => 1000;
my $count = 1000;
my @seen = 1000, 1000;

my $o = Reader.new;
my $r;
$r = $o.plus($_) for ^N;     is $r, 203, "the file's scalar";
$r = $o.key('a') for ^N;     is $r, 1, "the file's hash";
$r = $o.count for ^N;        is $r, 0, "the class body's scalar";
$r = $o.seen(1) for ^N;      is $r, 8, "the class body's array";
$r = $o.both($_) for ^N;     is $r, 203, 'both in one body';

$o.set(10);
is $o.plus(1), 11, 'a store by another method is seen';
is file-q(), 10, 'and by a sub of the file';
$o.up for ^5;
is $o.count, 5, 'a counter of the class body';
is $o.both(1), 16, 'and both';
is $q, 1000, "the caller's scalar is untouched";
is $count, 1000, "so is the one named like the class body's";

# The same name in the class body and around the class.
my $n = 'file';
class Shadow {
    my $n = 'class';
    method n()        { $n }
    method set-n($v)  { $n = $v }
    my class Nested { method n() { $n } }
    method nested()   { Nested.n }
}
$r = Shadow.n for ^N;        is $r, 'class', 'the nearer variable';
$r = Shadow.nested for ^N;   is $r, 'class', 'from a nested class too';
Shadow.set-n('new');
is Shadow.n, 'new', 'after a store';
is Shadow.nested, 'new', 'in the nested class';
is $n, 'file', 'the outer one keeps its value';

# Inheritance: each method reads the variable of its own class body.
class Base  { my $w = 'base';  method w() { $w } }
class Derived is Base { my $w = 'derived'; method v() { $w } }
$r = Derived.w for ^N;       is $r, 'base', "a parent's method reads the parent's variable";
$r = Derived.v for ^N;       is $r, 'derived', "the child's method the child's";

# A role with a variable of its own.
role Counted { my $c = 0; method next-c() { $c = $c + 1; $c }; method c() { $c } }
class A1 does Counted { }
class A2 does Counted { }
A1.next-c for ^N;
is A1.c, N, "a role body's variable";
$r = A1.c for ^N;
is $r, N, 'read often';
is A2.c, 0, 'each class that does the role has its own';

# A name that a later file brings in.
class Late { method k() { $q } }
$r = Late.k for ^N;
EVAL 'our $q = 5; 1';
is Late.k, 1000, 'an `our` of the name declared later is another variable';
