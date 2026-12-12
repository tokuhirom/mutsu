use Test;

# A list smartmatch's right-hand element written as a variable matches with
# the value it holds. From Hyperscript: `given $k, $v { when $, Bool {...} }`.

plan 6;

ok (1, True) ~~ ($, Bool), 'an anonymous $ element matches anything';
my $y = Int;
ok (1,) ~~ ($y,), 'a variable holding a type object matches as that type';
nok ('a',) ~~ ($y,), 'and rejects a value of another type';
my @a = 1;
ok @a ~~ ($y,), 'an Array left side too';
my $v = 3;
ok (3,) ~~ ($v,), 'a variable holding a value matches that value';

sub classify($k, $v) {
    given $k, $v {
        when 'class', Str { 'class' }
        when $, Bool      { 'bool' }
        default           { 'other' }
    }
}
is classify('required', True), 'bool', 'given/when with ($, Bool)';
