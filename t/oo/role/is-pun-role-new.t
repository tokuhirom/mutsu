use Test;

# After `class S is R`, `R.new` still constructs with the role's attributes,
# and the class the header punned still works (#20516).

plan 7;

role R {
    has @.items;
    has $.label = 'none';
    method put($x) { @!items.push($x); self }
}
class S is R { }

is R.new(items => (1, 2)).items.raku, '[1, 2]', 'a List is coerced into the role\'s array attribute';
is R.new(items => [3]).items.raku, '[3]', 'an Array is not itemized';
is R.new.label, 'none', 'an attribute default';
is S.new(items => (4, 5)).items.raku, '[4, 5]', 'the class the header punned';
ok S.new ~~ R, 'which does the role';

my @a is R;
@a.put(6).put(7);
is @a.items.raku, '[6, 7]', 'a container trait of the role after the pun';
is R.new(items => (8,)).put(9).items.raku, '[8, 9]', 'the role\'s methods on its pun';
