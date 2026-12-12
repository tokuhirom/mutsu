use Test;

# `.does` with a mixin type object (`Str but R`, the composed type
# `Str+{R}`): the receiver does its base type and every role mixed in, as
# smartmatch answers (Needle::Compile's `StrType`, #21438).

plan 8;

role R {}
role S {}
my $t = Str but R;

ok  ("a" but R).does($t), 'a Str with R does Str+{R}';
nok "a".does($t),         'a plain Str does not';
nok ("a" but S).does($t), 'a Str with another role does not';
nok (5 but R).does($t),   'an Int with R does not';
ok  ("a" but R) ~~ $t,    'smartmatch agrees';

my $u = (Str but R) but S;
ok  (("a" but R) but S).does($u), 'a Str with both roles does Str+{R}+{S}';
nok ("a" but R).does($u),         'one of the two roles is not enough';

my constant StrType = Str but R;
ok ("foo" but R).does(StrType), 'through a constant (Needle::Compile)';
