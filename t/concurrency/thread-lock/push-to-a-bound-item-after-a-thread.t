use v6;
use Test;

# `my @a := $item` makes `@a` the array in the item. Its pushes land there
# after a thread has started too (#23931).

plan 6;

await start { 1 };

sub f { my @a = 1; my @b; @a, @b }
my (@x, @y) := f();
@y.push(3);
is @y, '3', 'bound from a list a sub returned';
@y.append(4, 5);
is @y, '3 4 5', 'append';
@y.unshift(1);
is @y.elems, 4, 'unshift';
is @y.pop, 5, 'pop';

my @f := [1];
for 1, 2 { if $_ == 1 { my $n = 3; @f.push(5) } }
is @f, '1 5', 'from a nested block';

class Sched {
    has @!f = 1, 2, 3;
    has $!l = Lock.new;
    method go {
        my (@now, @future) := $!l.protect: {
            my (:@now, :@future) := @!f.classify: { $_ < 3 ?? 'now' !! 'future' };
            @now, @future
        }
        @future.push(9);
        "@now[] | @future[]"
    }
}
is Sched.new.go, '1 2 | 3 9', 'from a protected block';
