use Test;

# A block that calls a method of a type it names (`cas $!head, -> $n {
# Node.new(...) }`, #11482), and names a variable has too.

plan 19;

class Node { has $.value; has $.next; method made($v) { self.new(value => $v) } }
class Stack {
    has $.head;
    method push($value) { cas $!head, -> $next { Node.new(:$value, :$next) }; self }
    method push-topic($value) { cas $!head, { Node.new(:$value, next => $_) }; self }
    method pop() {
        my $taken;
        cas $!head, -> $current { $current.defined ?? do { $taken = $current.value; $current.next } !! fail 'empty' };
        $taken
    }
    method list() { my $at = $!head; gather while $at.defined { take $at.value; $at = $at.next } }
}
my $stack = Stack.new;
$stack.push($_) for ^5;
is $stack.list.join(','), '4,3,2,1,0', 'each push keeps the node before it';
is (^5).map({ $stack.pop }).join(','), '4,3,2,1,0', 'pop';
$stack.push-topic($_) for ^3;
is $stack.list.join(','), '2,1,0', 'with the topic';

sub each(&code, *@items) { @items.map({ code($_) }) }
is each(-> $v { Node.new(value => $v).value }, 1, 2, 3).join(','), '1,2,3', 'a class of the file';
is each(-> $v { Node.made($v).value }, 1, 2, 3).join(','), '1,2,3', 'a method of its own';
is each(-> $v { Array.new($v, 1).elems }, 1, 2).join(','), '2,2', 'a core type';
sub inner() { my class Node { method new(*%h) { 'inner ' ~ %h<value> } }; each(-> $v { Node.new(value => $v) }, 1, 2) }
is inner().join(','), 'inner 1,inner 2', 'a class of the sub';
is each(-> $v { Node.new(value => $v).value }, 1, 2).join(','), '1,2', 'and the outer one after it';

# A variable of the name.
sub scalar() { my $Node = [0]; each(-> $v { $Node.push($v); $Node.elems }, 1, 2) }
is scalar().join(','), '2,3', 'a scalar called as the type';
sub term() { my \Node = [0]; each(-> $v { Node.push($v); Node.elems }, 1, 2) }
is term().join(','), '2,3', 'a term called as the type';
sub capture(::T $x) { each(-> $v { T.new.defined ~ T.^name ~ $v }, 1, 2) }
is capture(5).join(','), 'TrueInt1,TrueInt2', 'a type capture';
is capture('a').join(','), 'TrueStr1,TrueStr2', 'bound anew by each call';
role Maker[::T] { method make() { each(-> $v { T.new(value => $v).value }, 1, 2) } }
class Made does Maker[Node] { }
is Made.make.join(','), '1,2', 'a type parameter of a role';
enum Colour <Red Green>;
is each(-> $v { Green.value + $v }, 1, 2).join(','), '2,3', 'an enum value';
constant Fixed = [1, 2];
is each(-> $v { Fixed.elems + $v }, 1, 2).join(','), '3,4', 'a constant';

class Writes { method set(\x, $v) { x = $v } }
sub written() { my $s = 0; each(-> $v { Writes.set($s, $v) }, 1, 2).eager; $s }
is written(), 2, 'an argument the method writes';
my $count = 0;
class Counts { method new() { $count++; self.bless } }
each(-> $v { Counts.new }, 1, 2, 3).eager;
is $count, 3, 'a constructor of its own';
Node.^find_method('made').wrap(method (|) { 'wrapped' });
is each(-> $v { Node.made($v) }, 1, 2).join(','), 'wrapped,wrapped', 'a wrapped method';
is (try each(-> $v { Node.nothing($v) }, 1).eager) // $!.^name, 'X::Method::NotFound', 'no such method';
