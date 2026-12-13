use Test;

# A class whose only `perl` candidates are `multi`s on a defined invocant
# (`multi method perl(::?CLASS:D:)`) still renders its type object: the multis
# join the inherited `Mu.perl` candidates, so `.raku` and `.perl` of the type
# object fall through to Mu's body (Duo, Hash::MultiValue, JsonC).

plan 7;

class Duo { has $.a; multi method perl(::?CLASS:D: --> Str) { "duo" } }

is Duo.raku, 'Duo', '.raku of the type object falls through to Mu';
is Duo.new(a => 1).raku, 'duo', '.raku of an instance answers the user perl';
is Duo.new(a => 1).perl, 'duo', '.perl of an instance answers the user perl';
isa-ok Duo, Duo, 'isa-ok renders the type object';

class Single { method perl(::?CLASS:D:) { "s" } }
dies-ok { Single.raku }, 'a single defined-only perl still answers (and rejects) the type object';

class Both { multi method perl(::?CLASS:U:) { "U" }; multi method perl(::?CLASS:D:) { "D" } }
is Both.raku, 'Both', '.raku of the type object is its name when perl is only multis';
is Both.perl, 'U', '.perl of the type object picks the multi that accepts it';
