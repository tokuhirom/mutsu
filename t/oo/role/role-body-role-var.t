use Test;

# #19926: `$?ROLE` in a role's own body (its statements, run at composition,
# not inside a method) is the role, as in rakudo; `$?CLASS` there is still the
# class being composed.
plan 6;

my @seen;
role R2 { @seen.push: "R2:" ~ $?ROLE.^name }
class D does R2 {}
ok @seen.grep('R2:R2'), 'a plain role body sees itself as $?ROLE';

role R3[$t] { @seen.push: "R3:" ~ $?ROLE.^name }
class E does R3[Int] {}
ok @seen.grep('R3:R3'), 'so does a parametric role body';

role RC { @seen.push: "RC:" ~ $?CLASS.^name ~ "/" ~ $?ROLE.^name }
class K does RC {}
ok @seen.grep('RC:K/RC'), '$?CLASS is the composing class, $?ROLE the role';

role R4 { my $r = $?ROLE; method m { $r.^name } }
class F does R4 {}
is F.new.m, 'R4', 'a body lexical holding $?ROLE keeps the role';

role R5 { method m { $?ROLE.^name } }
class G does R5 {}
is G.new.m, 'R5', 'a method still sees its role';

role RM { @seen.push: "RM:" ~ $?ROLE.^name }
my $o = 42 but RM;
ok @seen.grep('RM:RM'), 'a role mixed in at run time sees itself too';
