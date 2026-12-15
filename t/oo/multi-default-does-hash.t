use Test;

# `%h does R` keeps the variable on the plain Hash node that carries the
# composition: multi dispatch ranks and caches it as the composed view, so
# an `is default` candidate for the role still settles a tie with an
# Associative one (Hash::Util's lock_value / unlock_value).

plan 6;

role R { }
multi sub pick(Associative:D \h) { "assoc" }
multi sub pick(R:D \h) is default { "R" }

my %h = a => 1;
is pick(%h), "assoc", 'plain hash takes the Associative candidate';
%h does R;
is pick(%h), "R", 'after does, the is-default role candidate wins';
my %k = b => 2;
is pick(%k), "assoc", 'another plain hash is not affected by the cache';

multi sub typed(Hash:D $h) { "hash" }
multi sub typed(R:D $h) is default { "R" }
is typed(%h), "R", 'Hash:D vs role tie goes to is default';

role L { method lv($k) { self } }
multi sub lock(Associative:D \h, \k) { (h does L).lv(k) }
multi sub lock(L:D \h, \k) is default { h.lv(k) }
my %x = a => 1;
ok lock(%x, "a") =:= %x, 'first call composes and returns the hash';
ok lock(%x, "a") =:= %x, 'second call takes the role candidate';
