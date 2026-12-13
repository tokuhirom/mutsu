use Test;

# A class stub's `is` parents apply to the type: the real declaration
# inherits from them even when it names none (#21975).

plan 5;

class P { method hi { "P" } }
class Q { method q { "Q" } }
role R { method r { "R" } }

class C is P does R { ... }
class C { }
is C.hi ~ C.r, 'PR', 'stub parent and role both reach the real declaration';

class F is P { ... }
class F { }
is F.hi, 'P', 'stub parent alone reaches the real declaration';
is F.^mro.map(*.^name).join(' '), 'F P Any Mu', 'MRO of a stub-only parent';

class D is P { ... }
class D is Q { }
is D.^mro.map(*.^name).join(' '), 'D P Q Any Mu', "stub parents come before the real declaration's own";
is D.hi ~ D.q, 'PQ', 'methods of both parents';
