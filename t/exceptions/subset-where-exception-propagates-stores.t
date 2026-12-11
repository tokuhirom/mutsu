use Test;

# An exception thrown by a subset's `where` predicate propagates out of every
# store-side type check -- attributes, typed elements, `.new` initialization,
# return values, mutators -- instead of turning into a type-check failure
# (#20989; parameter binding and scalar assignment are #20982).

plan 20;

my subset U where { die "u" };

class C { has U $.a is rw; }
class D { has U @.xs; has U %.h; }

sub dies-with-u(&code, $what) {
    try code();
    is $!.message, 'u', $what;
}

my $c = C.new;
dies-with-u({ $c.a = 1 }, 'rw attribute assignment');
dies-with-u({ C.new(a => 2) }, 'attribute initialization in .new');
dies-with-u({ D.new(xs => [1]) }, 'typed array attribute initialization');
dies-with-u({ D.new(h => {k => 1}) }, 'typed hash attribute initialization');

my U @arr;
dies-with-u({ @arr[0] = 1 }, 'array element store');
dies-with-u({ @arr = 1, 2 }, 'array list assignment');
dies-with-u({ @arr = 1..3 }, 'array range assignment');
dies-with-u({ @arr.push(1) }, '.push');
dies-with-u({ @arr.append(1, 2) }, '.append');
dies-with-u({ @arr.unshift(1) }, '.unshift');
dies-with-u({ @arr.splice(0, 0, 1) }, '.splice');
dies-with-u({ @arr[0]++ }, 'element postincrement');
dies-with-u({ @arr[0] := 1 }, 'element binding');

my U %h;
dies-with-u({ %h<k> = 1 }, 'hash element store');
dies-with-u({ %h = a => 1 }, 'hash list assignment');
dies-with-u({ %h<k> := 1 }, 'hash element binding');

sub r(--> U) { 1 }
dies-with-u({ r() }, 'sub return value');
sub rr(Int $x --> U) { $x }
dies-with-u({ rr(1) }, 'return value of a routine with parameters');
class E { method m(--> U) { 1 } }
dies-with-u({ E.m }, 'method return value');

dies-with-u({ Array[U].new(1) }, 'Array[U].new');
