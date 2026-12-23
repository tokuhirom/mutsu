use Test;

# https://github.com/tokuhirom/mutsu/issues/23287
# `nextwith`/`callwith` hand their own arguments on; the candidates themselves
# were chosen by the arguments of the original call.

plan 14;

{
    multi a(Int $x) { nextwith("s") }
    multi a(Cool $x) { "cool $x" }
    is a(1), "cool s", 'nextwith reaches the next candidate with the new argument';
}

{
    multi b(Int $x) { callwith("s") ~ "!" }
    multi b(Any $x) { "any $x" }
    is b(1), "any s!", 'callwith does so too';
}

{
    my class A is Array { method new(|c) { nextwith(1, 2) } }
    is A.new.elems, 2, 'nextwith from the new of an Array subclass';
    isa-ok A.new, A, '... constructs the subclass';
}

{
    my class A is Array { method new(|c) { nextwith(1..3) } }
    is A.new.elems, 3, 'a lone Range is spread';
}

{
    my class A is Array { method new(|c) { self.Array::new(1, 2) } }
    is A.new.elems, 2, 'self.Array::new reaches the native constructor';
    isa-ok A.new, A, '... for the subclass';
    my class L is List { method new(|c) { self.List::new(1, 2) } }
    is L.new.elems, 2, 'self.List::new does so too';
    my class S is Set { method new(|c) { self.Set::new(1, 2) } }
    is S.new.elems, 2, 'self.Set::new does so too';
}

{
    my class A is Array { method push(|c) { nextwith(7) } }
    my $a = A.new;
    $a.push(1);
    is $a[0], 7, 'nextwith into Array.push';
}

{
    my class A is Array { method splice(|c) { nextwith(0, 1) } }
    my $a = A.new(1, 2, 3);
    $a.splice(1, 2);
    is $a.elems, 2, 'nextwith into Array.splice changes the array';
    is $a[0], 2, '... by its own arguments';
}

{
    my $ran = 0;
    my sub s { (1, 2).map({ $ran++; $_ }) }
    my class L is List { method new(|c) { nextwith(s()) } }
    my $l = L.new;
    is $ran, 0, 'a Seq handed to List.new is not read';
    is $l.elems, 1, '... and is one element';
}
