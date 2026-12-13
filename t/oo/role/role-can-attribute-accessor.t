use Test;

# A role type object answers `.can` as its pun: a public attribute's
# accessor is there (WebService::FootballData asks `Role.can('request')`).

plan 4;

role R { has $.request is required; has $!hidden; method foo { } }
ok R.can('request'), 'a public attribute accessor';
ok R.can('foo'), 'a method';
nok R.can('hidden'), 'a private attribute has no accessor';
nok R.can('nope'), 'an unknown name';
