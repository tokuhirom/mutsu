use v6;
use Test;

# A method called on an element (`@c[0].take-next(...)`) gets the containers of
# its `is rw` arguments, also when another argument is a Seq that is not read
# yet. The program declares a method with a sigilless invocant, because only
# then does the subscript hand over the element's container.

plan 7;

class Raw { method itself(\SELF:) { SELF } }
class Reader {
    method take-next(@values, Int $index is rw) { @values[$index++] }
}

my @readers = Reader.new, Reader.new;
my %readers = a => Reader.new;

{
    my Int $index = 0;
    is @readers[0].take-next((5, 6).flatmap({ $_ }), $index), 5, 'a flatmap Seq beside an is rw argument';
    is $index, 1, '... and the variable is written';
}
{
    my Int $index = 1;
    is @readers[1].take-next((5, 6).flatmap({ $_ }).List.map({ $_ + 1 }), $index), 7, 'a map over a lazy List';
    is $index, 2, '... and the variable is written';
}
{
    my Int $index = 0;
    is %readers<a>.take-next((gather { take 8 }), $index), 8, 'a gather, on a hash element';
    is $index, 1, '... and the variable is written';
}
{
    sub all-of(@values) {
        my Int $index = 0;
        <x y>.kv.map(-> $i, $key { $key => @readers[$i].take-next(@values, $index) }).Hash
    }
    is-deeply all-of((5, 6).flatmap({ $_ })), %(x => 5, y => 6), 'the index is shared by the calls of a map block';
}
