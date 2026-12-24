use Test;

# An enum is narrower than the type of its values, a string enum included (#23431).
plan 8;

enum Kind (male => 'male', both => 'both');
multi sub pick(Str $k) { "Str $k" }
multi sub pick(Kind $k) { "Kind $k" }
is pick(both), 'Kind both', 'a string enum value takes the enum candidate';
is pick('both'), 'Str both', 'a plain string takes the Str one';

multi sub with-default(Str $k) { "Str $k" }
multi sub with-default(Kind $k = both) { "Kind $k" }
is with-default(), 'Kind both', 'the default of the enum candidate';
is with-default(male), 'Kind male', 'an argument for it';

enum Num-Kind (one => 1, two => 2);
multi sub number(Int $k) { 'Int' }
multi sub number(Num-Kind $k) { 'Num-Kind' }
is number(two), 'Num-Kind', 'an integer enum';
is number(2), 'Int', 'a plain integer';

sub only-str(Str $k) { "Str $k" }
is only-str(both), 'Str both', 'a Str parameter accepts the enum value';
ok both ~~ Str, 'which is a Str';
