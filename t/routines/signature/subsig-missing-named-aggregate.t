use v6;
use Test;

# A named `%` / `@` sub-signature parameter that the unpacked value does not
# carry binds an empty Hash / Array, also on a `for` loop's pointy block
# (Sprockets' locator, #22560).

plan 5;

my %paths = app => { directories => ['a/'] };
for %paths.kv -> $, $ (:@directories, :%prefixes) {
    is-deeply @directories, ['a/'], 'the passed named array binds';
    is %prefixes.elems, 0, 'the absent named hash is empty';
}
for ({ a => 1 },) -> $ (:@d, *%) { is @d.elems, 0, 'the absent named array is empty' }
for ({ prefixes => { js => 'x' } },) -> $ (:%prefixes) {
    is %prefixes<js>, 'x', 'a passed named hash still binds';
}
for ({},) -> $ (:%h = { k => 1 }) { is %h<k>, 1, 'a default still applies' }
