use Test;

# Several roles mixed into one value stand in line for a method, the newest
# first and the value's own last: `callsame` and its kin walk the line, and
# `.+` / `.*` call all of it (#23097).

plan 27;

role A { method tag { "a" }; method uc { "a" ~ callsame }; method with($x) { "a$x" } }
role B { method tag { "b" ~ callsame }; method uc { "b" ~ callsame }; method with($x) { "b" ~ callwith($x + 1) } }
role D { method tag { "d" ~ callsame } }

is ((5 but A) but B).tag, 'ba', 'callsame reaches the older role';
is (((5 but A) but B) but D).tag, 'dba', 'and the one before it';
is (("x" but A) but B).uc, 'baX', 'the value is last';
is ((5 but A) but B).with(1), 'ba2', 'callwith passes its own arguments';
is ((sub { 1 } but A) but B).tag, 'ba', 'on a routine';
is ((Int but A) but B).tag, 'ba', 'on a type object';
my @a = 1, 2; @a does A; @a does B;
is @a.tag, 'ba', 'on an array given the roles one by one';

role Next { method tag { nextsame } }
is ((5 but A) but Next).tag, 'a', 'nextsame';
role Callee { method tag { "n" ~ nextcallee()(self) } }
is ((5 but A) but Callee).tag, 'na', 'nextcallee is the older role';
role CalleeUc { method uc { "n" ~ nextcallee()(self) } }
is ("x" but CalleeUc).uc, 'nX', 'nextcallee is the method of the value';
role Twice { method tag { "t" ~ callsame() ~ (callsame() // "-") } }
is ((5 but A) but Twice).tag, 'ta-', 'a second callsame finds nothing more';
role Own { has $.v = 3; method tag { $!v } }
role Other { has $.w = 4; method tag { $!w ~ callsame } }
is ((5 but Own) but Other).tag, '43', 'each role reads its own attributes';
role P[$n] { method tag { $n ~ (callsame() // '') } }
is ((5 but P[1]) but P[2]).tag, '21', 'one role with two arguments';

class C { method tag { "c" } }
is ((C but A) but B).tag, 'ba', 'a class: the role that does not defer ends the line';
is ((C but Next)).tag, 'c', 'a class: its own method is last';
is ((C.new but A) but B).tag, 'ba', 'an instance';

is-deeply ((5 but A) but B).+tag, ('ba', 'a'), '.+ calls every role';
is-deeply ((5 but A) but B).*tag, ('ba', 'a'), '.* does too';
is-deeply ((5 but A) but B).+with(1), ('ba2', 'a1'), 'with arguments';
is-deeply ((C but A) but B).+tag, ('ba', 'a', 'c'), 'a class adds its own';
is-deeply ((5 but Own) but Other).+tag, ('43', 3), 'each with its attributes';
role E { method elems { 7 } }
my @e = 1, 2; @e does E;
is-deeply @e.+elems, (7, 2, 7), 'a builtin answers per level, the upper one asking the mixin';
is-deeply ([1, 2] but A).+elems, (2, 2), 'a role without the method adds nothing';
is-deeply [1, 2].+elems, (2, 2), 'an Array has no elems of its own';
role Dies { method tag { die "x" } }
dies-ok { ((5 but Dies) but A).+tag }, 'a role that dies ends the call';
is-deeply (5 but A).*nope, (), '.* of a method nobody has';
throws-like { (5 but A).+nope }, X::Method::NotFound, '.+ of one';
