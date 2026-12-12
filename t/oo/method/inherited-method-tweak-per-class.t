use Test;

# A `TWEAK` declared as a method (not a submethod) is inherited, so it runs
# once for every class of the MRO that has it, own or inherited (#20791).

plan 6;

my @log;

class P { method TWEAK { @log.push: "P:" ~ self.^name } }
class Q is P {}
Q.new;
is-deeply @log, ['P:Q', 'P:Q'], 'an inherited method TWEAK runs for the parent and the child';

@log = ();
class R is Q {}
R.new;
is @log.elems, 3, 'it runs once per class of a deeper MRO';

@log = ();
class S is Q { submethod TWEAK { @log.push: 'S' } }
S.new;
is-deeply @log, ['P:S', 'P:S', 'S'], 'a submethod TWEAK replaces the inherited one for its own class only';

@log = ();
class T { submethod TWEAK { @log.push: 'T' } }
class U is T {}
U.new;
is-deeply @log, ['T'], 'a submethod TWEAK is not inherited';

role Ro { method TWEAK { @log.push: 'Ro' } }

@log = ();
class Pun is Ro {}
Pun.new;
is @log.elems, 2, 'a role pun inherited as a parent runs its method TWEAK per class';

@log = ();
class Doer does Ro {}
class Sub is Doer {}
Sub.new;
is @log.elems, 2, 'a role-composed method TWEAK is inherited by a subclass';
