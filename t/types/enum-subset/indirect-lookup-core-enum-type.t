use Test;

# `::('Order')` is the core enum's type object, not the string "Order", and
# so is every core enum's type name looked up indirectly (#21197).

my @enums = Order, Endian, Signal, SeekType, PromiseStatus, FileChangeEvent, ProtocolFamily;

plan 2 * @enums + 3;

for @enums -> \E {
    my $name = E.^name;
    ok ::($name) === E, "::('$name') is the $name type object";
    is ::($name).WHAT.raku, $name, "::('$name').WHAT is ($name)";
}

is ::('Order').gist, '(Order)', 'its gist is the type object\'s';
is ::('Order::Less'), Less, 'a qualified variant still resolves';
is ::('Order').enums.elems, 3, 'methods of the enum type work through it';
