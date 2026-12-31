use Test;

# A store of a whole array keeps the array's element type. It used to free the
# text of the type's name and store an equal one, while another thread was
# reading it for the type check of a push. Unsynchronized concurrent mutation
# has no defined answer in Raku, so this pins mutsu's guarantee, not a Raku
# one: every round finishes, and no push is refused for a type that is not
# there.

plan 4;

sub restructure-beside(@a, &store) {
    await (^6).map: -> $i {
        start {
            for ^200 -> $k {
                # Another thread's store may leave nothing to remove: that
                # answers a Failure, which `so` takes.
                if $i == 1    { @a.push($k); so @a.pop }
                elsif $i == 2 { @a.unshift($k); so @a.shift }
                elsif $i == 3 { @a.append(1, 2); so @a.splice(0, 2) }
                else          { store() }
            }
        }
    }
}

for ^4 {
    my int @a = ^20;
    restructure-beside(@a, { @a>>.=succ });
    restructure-beside(@a, { @a >>+=>> 1 });
}
pass 'a native array';

for ^4 {
    my Int @a = ^20;
    restructure-beside(@a, { @a = 1, 2, 3 });
}
pass 'an Array[Int]';

my int @n = 1, 2;
@n = 3, 4;
is @n.of.^name, 'int', 'a native array keeps its type';
my Int %h = a => 1;
%h = b => 2;
is %h.of.^name, 'Int', 'a Hash keeps its type';
