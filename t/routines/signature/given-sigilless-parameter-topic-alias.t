use Test;

plan 6;

sub bump(\v) { v = v + 1 }
sub via-given(\x) { given x { bump($_) }; x }
my $number = 1;
via-given($number) for ^3;
is $number, 4, 'given topic relays a sigilless parameter container';

sub assign-topic(\x) { given x { $_ = 'set' }; x }
my $text = 'old';
is assign-topic($text), 'set', 'given assignment returns the new value';
is $text, 'set', 'given assignment reaches the caller';

my $bound-source = 1;
my \bound := $bound-source;
given bound { $_ = 8 }
is $bound-source, 8, 'given aliases a sigilless lexical bound to a variable';

my \immutable = 1;
dies-ok { given immutable { $_ = 2 } }, 'given rejects an immutable sigilless value';
dies-ok { assign-topic(1) }, 'a sigilless parameter bound to a value stays immutable';
