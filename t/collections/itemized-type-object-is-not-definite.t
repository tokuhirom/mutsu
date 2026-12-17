use Test;

# `.item` on a type object leaves it a type object: `.DEFINITE` stays False,
# also once it is passed on (Red's cross product of `[Any, 2]` rejected the
# itemized `Any` as an unsupported projection value, #22449).

plan 6;

nok Any.item.DEFINITE, 'Any.item is not DEFINITE';
nok Int.item.DEFINITE, 'Int.item is not DEFINITE';
my $x;
nok $x.item.DEFINITE, 'an unset variable itemized is not DEFINITE';
sub definite($v) { $v.DEFINITE }
nok definite(Any.item), 'still not DEFINITE as an argument';
ok (Any,).item.DEFINITE, 'an itemized List is DEFINITE';
ok 5.item.DEFINITE, 'an itemized Int value is DEFINITE';
