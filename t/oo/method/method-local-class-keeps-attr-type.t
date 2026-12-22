use Test;

# A `my class` declared inside a method of a class is that method's own: the
# class's attribute types keep naming the outer type of that spelling (#22996).
plan 5;

class Item { }
class Holder {
    has Item %.items;
    has Item $.one;
    method store() {
        my $d = Item;
        { my class Item { }; %!items = (a => $d.new); $!one = $d.new }
        self
    }
    method later($v) { $!one = $v; self }
}

my $h = Holder.new.store;
ok $h.items<a> ~~ Item, 'a hash attribute element stored next to the method-local class';
ok $h.one ~~ Item, 'a scalar attribute stored next to the method-local class';
ok $h.later(Item.new).one ~~ Item, 'another method stores the outer type after the class ran';

class C { my class Inner { }; has Inner $.x; method set { $!x = Inner.new; self } }
is C.new.set.x.^name, 'C::Inner', 'a class-body my class still types the attribute';

throws-like { Holder.new.later(5) }, X::TypeCheck::Assignment,
    'the attribute still rejects another type';
