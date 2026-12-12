use Test;

# Two re-dispatches the VM makes on its own run through the compiled method
# resolver (#20195): invoking a multi method's dispatcher (from `^find_method`
# or `.can`) re-dispatches on its first argument, and a Positional subclass
# that overrides `iterator` answers the Iterable methods from that iterator.

plan 7;

class Foo {
    multi method bar(Int $x) { "int $x" }
    multi method bar(Str $x) { "str $x" }
}
class Kid is Foo { }
my &m = Kid.^find_method('bar');
is m(Kid.new, 1), 'int 1', 'a ^find_method multi dispatcher picks the Int candidate';
is m(Kid.new, 'a'), 'str a', 'and the Str candidate';
is Kid.can('bar')[0](Kid.new, 2), 'int 2', 'a .can multi dispatcher re-dispatches too';

class Rev is Array { method iterator { self.List.reverse.iterator } }
my $r = Rev.new(1, 2, 3);
is-deeply $r.map(* * 2).List, (6, 4, 2), 'map answers from the overriding iterator';
is-deeply $r.grep(* > 1).List, (3, 2), 'so does grep';
is $r.join(','), '1,2,3', 'join keeps the reified elements';
is $r.first, 1, 'first keeps the reified elements';
