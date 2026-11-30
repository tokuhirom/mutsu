use v6;
use Test;

plan 4;

class Plain {
    has @.values;
    method store(*@source) {
        @!values = @source;
        @source.raku
    }
}

my $plain = Plain.new;
is $plain.store(1, Nil, 3), '[1, Nil, 3]', 'attribute store does not change the slurpy source';
is $plain.values.raku, '[1, Any, 3]', 'Nil decays when a slurpy list is stored in an array attribute';

class Typed {
    has Int @.values;
    method store(*@source) { @!values = @source; self }
}
is Typed.new.store(1, Nil, 3).values.raku, 'Array[Int].new(1, Int, 3)',
    'typed array attribute uses its element type for Nil';

class Defaulted {
    has @.values is default(42);
    method store(*@source) { @!values = @source; self }
}
is Defaulted.new.store(1, Nil, 3).values.raku, '[1, 42, 3]',
    'array attribute uses its declared element default for Nil';

# vim: expandtab shiftwidth=4
