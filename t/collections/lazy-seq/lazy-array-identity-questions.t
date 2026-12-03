use Test;

plan 21;

# An `Array` with a lazy tail reads its elements through a plain lazy view,
# and answers questions about itself -- its type, rendering, descriptor, the
# type a refusal names, `sink` -- as the Array it is (ADR-19760 §6, Option C).
# Each answer below is rakudo 2026.11's.

my @a = 1..*;
is @a.^name, 'Array', '.^name of a lazy array';
is @a.WHAT.raku, 'Array', '.WHAT of a lazy array';
is @a.gist, '[...]', '.gist renders the array placeholder';
is @a.Str, '...', '.Str renders the Str placeholder';
is @a.raku, '[...]', '.raku renders the array placeholder';
is @a.default.raku, 'Any', '.default of an untyped lazy array';
is @a.of.raku, 'Mu', '.of of an untyped lazy array';
is @a.sum.exception.message, 'Cannot .sum a lazy list onto a Array',
    'a refused .sum names Array';
is @a.pick.exception.message, 'Cannot .pick from a lazy list onto a Array',
    'a refused .pick names Array';
is @a.item.^name, 'Array', '.item keeps the array';
ok @a.isa(Array), '.isa(Array) of a lazy array';
nok @a.isa(Seq), '... and not .isa(Seq)';
ok @a.does(Positional), '.does(Positional)';
ok @a.can('push'), '.can(push)';

my Int @t is default(7) = lazy 1, 2;
is @t.default, 7, '.default of a typed lazy array';
is @t.of.raku, 'Int', '.of of a typed lazy array';

# Element questions still read the elements.
is-deeply @a.head(3), (1, 2, 3).Seq, '.head pulls the elements';
is-deeply @a.map(* * 2).head(3), (2, 4, 6).Seq, '.map streams the elements';

sink @a;
pass 'sinking a lazy array does not force it';

my @g = lazy gather { take 1; take 2 };
is @g.gist, '[...]', 'a lazy gather array renders as an array';
is @g.^name, 'Array', '... and reports Array';
