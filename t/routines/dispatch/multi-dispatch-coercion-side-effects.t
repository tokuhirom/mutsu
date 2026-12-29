use Test;
plan 10;

my @converted;
class Item {
    has $.value;
    method new(Any $value) {
        @converted.push($value);
        self.bless(:$value)
    }
}
class Picker {
    multi method pick(Item(Any) $v) { $v.value }
    multi method pick(Int $v) { 'integer' }
    multi method pick(List:U $v) { 'type object' }

    multi method check(Item(Str) $v where { .value eq 'yes' }) { 'accepted' }
    multi method check(Any $v) { 'fallback' }
}

is Picker.pick(1), 'integer', 'an exact match wins';
is +@converted, 0, 'the other candidate did not construct an Item (#25377)';
is Picker.pick(List), 'type object', 'List:U beats the coercion as in SQL::Abstract';
is +@converted, 0, 'the type object did not reach the constructor';
is Picker.pick('abc'), 'abc', 'the selected candidate gets an Item';
is-deeply @converted, ['abc'], 'binding converts once';
is Picker.pick(Item.bless(:value<direct>)), 'direct', 'the target type is accepted too';
is +@converted, 1, 'the constructor does not run on a target instance';
is Picker.check('yes'), 'accepted', 'a trial bind checks where on the converted value';
is Picker.check('no'), 'fallback', 'a failed check leaves the wider candidate';
