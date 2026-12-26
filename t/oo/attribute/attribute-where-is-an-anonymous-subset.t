use v6;
use Test;

# `has Int $.x where ...` declares an attribute of an anonymous subset, as
# `my Int $x where ...` does for a variable (#24644).

plan 27;

class Scalars { has Int $.x is rw where * > 3; has $.y where Int|Str }
my ($x, $y) = Scalars.^attributes;
is $x.type.^name, '<anon>', 'the attribute has a type without a name';
is $x.type.^refinee.^name, 'Int', '... that refines the written type';
is $y.type.^refinee.^name, 'Any', '... or Any, without one';
ok 5 ~~ $x.type, 'a value the clause accepts is of the type';
nok 1 ~~ $x.type, '... and another is not';
is $x.gist, '<anon> $!x', 'the gist of the attribute';

is Scalars.new.x.^name, '<anon>', 'nothing assigned: the type object of the subset';
throws-like { Scalars.new(x => 1) }, X::TypeCheck::Assignment, 'the constructor checks the clause',
    message => /'$!x; expected <anon> but got Int (1)'/;
my $scalars = Scalars.new(x => 4);
$scalars.x++;
is $scalars.x, 5, 'a store the clause accepts';
throws-like { $scalars.x = 2 }, X::TypeCheck::Assignment, '... and one it refuses';

class Containers { has Int @.a where * > 3; has %.h where * > 3 }
is Containers.^attributes[0].type.^name, 'Positional[<anon>]', 'the clause is about the elements of an array';
my $containers = Containers.new(a => [4, 5], h => {a => 4});
is $containers.a.of.^name, '<anon>', '... which the array has as its type';
throws-like { Containers.new(a => [4, 1]) }, X::TypeCheck::Assignment, 'an element given to the constructor';
throws-like { $containers.a.push(1) }, X::TypeCheck::Assignment, 'an element pushed';
throws-like { $containers.a[7] = 1 }, X::TypeCheck::Assignment, 'an element assigned';
throws-like { $containers.h<b> = 1 }, X::TypeCheck::Assignment, 'a value of a hash';
is $containers.a.elems, 2, 'nothing was stored';

class Shared { my Int $.count where * < 3 = 1; }
is Shared.count, 1, 'an attribute of the class with a clause';
throws-like { Shared.count = 7 }, X::TypeCheck::Assignment, '... is checked too';

role Ranged[$low] { has $.x where * > $low }
class Four does Ranged[4] { }
is Four.new(x => 5).x, 5, 'a clause that reads a role parameter';
dies-ok { Four.new(x => 4) }, '... refuses what it should';

# The clause reads the lexicals around the class as they are now.
{
    my $limit = 3;
    class Limited { has $.x where * > $limit }
    is Limited.new(x => 4).x, 4, 'before the write';
    $limit = 9;
    dies-ok { Limited.new(x => 4) }, 'after a write to the lexical';
}
{
    my $limit = 3;
    class Closures {
        my $read = { $limit };
        my subset Above of Int where * > $limit;
        method read { $read() }
        method above($n) { $n ~~ Above }
    }
    $limit = 9;
    is Closures.read, 9, 'a closure of a class body sees a later write';
    nok Closures.above(4), '... and so does a subset declared there';
}
sub made($limit is copy) {
    my class Local { has $.x where * > $limit }
    my $before = Local.new(x => 4).x;
    $limit = 9;
    ($before, (try Local.new(x => 4)).defined)
}
is-deeply made(3), (4, False), 'a parameter that is written later';

throws-like { my subset Small of Int where * < 9; Small.new(3) }, X::AdHoc,
    'a subset with a clause makes no instances', message => /'Small'/;
