use Test;

# An array that a signature binds keeps the element type of the package the
# signature is written in when it goes on to another routine (#24432).

plan 8;

class Shop::Desk {
    role Item { }
    class Pen does Item { }
    class Tray { method count(Item @items) { @items.elems } }

    my multi found(Int:U $) { 1, Array[Item].new(Pen.new) }

    method literal { my ($n, Item @items) := (1, Array[Item].new); @items.^name }
    method called { my ($n, Item @items) := found(Int); @items.of.^name }
    method alone { my (Item @items) := (Array[Item].new,); @items.^name }
    method passed { my ($n, Item @items) := found(Int); Tray.new.count(@items) }
    multi method coerced(Int(Any) $x) { my ($n, Item @items) := found(Int); Tray.new.count(@items) }
    method hash { my ($n, Item %items) := (1, Hash[Item].new); %items.of.^name }
    method definite { my ($n, Int @items) := (1, Array[Int].new(1, 2)); @items.^name }
    method declared { my Item @items = Pen.new; Tray.new.count(@items) }
}

is Shop::Desk.literal, 'Array[Shop::Desk::Item]', 'an array bound by a declaration list';
is Shop::Desk.called, 'Shop::Desk::Item', 'the element type of an array a multi returned';
is Shop::Desk.alone, 'Array[Shop::Desk::Item]', 'a list of one variable';
is Shop::Desk.passed, 1, 'the array binds to a parameter of the same type';
is Shop::Desk.coerced("3"), 1, 'in a multi method with a coercion too';
is Shop::Desk.hash, 'Shop::Desk::Item', 'a hash';
is Shop::Desk.definite, 'Array[Int]', 'a built-in element type is itself';
is Shop::Desk.declared, 1, 'a declared array';
