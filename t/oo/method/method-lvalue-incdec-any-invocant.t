use Test;

# `++` / `--` on an `is rw` accessor whose invocant is not a variable: a call,
# a subscript, a method-object lookup (#19915). The invocant is evaluated
# once. Checked against rakudo 2026.11.

plan 6;

class K { has $.c is rw = 0 }

my $k = K.new;
my $calls = 0;
sub gk { $calls++; $k }
gk().c++;
++gk().c;
gk().c--;
is $k.c, 1, 'postfix and prefix ++/-- write through a call invocant';
is $calls, 3, 'the invocant is evaluated once per increment';

my @a = K.new;
@a[0].c++;
++@a[0].c;
is @a[0].c, 2, 'a subscript invocant';

role R { has $.c is rw = 0 }
class C { method m {} }
C.^find_method("m") does R;
C.^find_method("m").c++;
++C.^find_method("m").c;
is C.^find_method("m").c, 2, "a role's rw attribute on a method object from .^find_method";

my $s = sub {} but R;
sub gs { $s }
gs().c++;
is $s.c, 1, 'a role mixed into a Sub, through a call';

is (gk().c++), 1, 'postfix ++ gives the old value';
