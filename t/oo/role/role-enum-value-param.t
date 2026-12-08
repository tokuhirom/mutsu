use Test;

# An enum value as a role parameter selects a value-dispatched candidate
# (`role Event[ASSIGN] does Event`), as `sub f(ASSIGN)` does (#20468).

plan 6;

enum Kind <ASSIGN STORE>;

role Ev { method k { 'base' } }
role Ev[ASSIGN] does Ev { method t { 'assign' } }
role Ev[STORE] does Ev { method t { 'store' } }

is Ev[ASSIGN].^pun.t, 'assign', 'the ASSIGN candidate';
is Ev[STORE].new.t, 'store', 'the STORE candidate';
is Ev[ASSIGN].new.k, 'base', 'the candidate does the base role';

class C does Ev[STORE] { }
is C.new.t, 'store', 'a class composing the STORE candidate';

my constant AssignEvent = Ev[ASSIGN].^pun;
is AssignEvent.new.t, 'assign', 'a constant bound to a punned candidate';

role Tagged[Kind $k] { method kind { $k } }
is Tagged[STORE].new.kind, STORE, 'a typed enum role parameter still binds the value';
