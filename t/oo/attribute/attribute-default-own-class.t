use v6.d;
use Test;

# `::?CLASS` in an attribute's default is the class that declares the
# attribute, not the subclass being built (#23519).
plan 7;

class C { has $.v = ::?CLASS.^name; has $.w = $?CLASS.^name; has ::?CLASS $.t; has $.s = self.^name }
class D is C { }
is D.new.v, 'C', '`::?CLASS`';
is D.new.w, 'C', '`$?CLASS`';
is-deeply D.new.t, C, 'a typed attribute without a default';
is D.new.s, 'D', '`self` is the object';

role R { has $.v = ::?CLASS.^name }
role Q does R { }
class E does R { }
class F is E { }
class G does Q { }
class H is G { }
is E.new.v, 'E', 'a role: the class that composes it';
is F.new.v, 'E', 'also in a child class';
is H.new.v, 'G', 'and through another role';
