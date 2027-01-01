use Test;
use lib $?FILE.IO.parent(2).add('lib-file-scalars');
use CalledCode;

# A closure of the program that a module calls means the program's variables,
# and a whole assignment to a module's typed `our` variable checks the type.

plan 32;

my %h;
my @a;
my $s = 50;
my $before = inner-state;

for <attr copied getter> -> $way {
    for ^3 {
        Caller.new(cb => { %h{$way}++; @a.push: $way; $s++ })."$way"();
        Caller.new(cb => { @a[0] = $way; %h<x><y> = $way })."$way"();
    }
    is %h{$way}, 3, "$way: the program's hash";
    is %h<x><y>, $way, "$way: a nested element of it";
    is @a[0], $way, "$way: the program's array";
    is inner-state, $before, "$way: the module's variables are as they were";
}
is @a.elems, 9, 'every push reached the program\'s array';
is $s, 59, 'and every increment its scalar';
Caller.passed({ %h = z => 1; @a = 7, 8; $s = 1 });
is-deeply (%h, @a, $s), ({ z => 1 }, [7, 8], 1), 'whole assignments in a closure';
is inner-state, $before, 'the module\'s variables are as they were';

my Str %c = a => 'p';
my Str @d = 'p';
my Str $i = 'p';
for :&hash-to, :&array-to, :&scalar-to, :&my-hash-to, :&hash-expr, :&block-to {
    my &store = .value;
    store(3);
    lives-ok { store(4) }, "{.key}: an Int goes in";
    throws-like { store('s') }, X::TypeCheck::Assignment, "{.key}: a Str does not";
}
is-deeply (%c<a>, @d[0], $i), ('p', 'p', 'p'), 'the program\'s typed variables are as they were';

is (nested-after-map() xx 2).join('|'), '5 8|5 15', 'an outer variable after a .map over an inner one';
is %CalledCode::c.of, Int, 'the type is the module\'s';
is %c.of, Str, 'and the program\'s is its own';
