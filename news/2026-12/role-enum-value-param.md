# An enum value is a role parameter (`role Event[ASSIGN]`)

A role candidate whose parameter is an enum value (`role Event[ASSIGN] does
Event`, in Trait::Traced's Traced::Attribute and Traced::Variable) was refused
at parse time and again at registration with "Invalid type 'ASSIGN' in role
parameter list". Both checks now accept an enum value, and candidate
selection compares the argument with it by value -- the nominal binding alone
accepted any value of the enum, so `Ev[ASSIGN]` picked the last-declared
candidate -- as multi dispatch already does for `sub f(ASSIGN)` (#20468).
