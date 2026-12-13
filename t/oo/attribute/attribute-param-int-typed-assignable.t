use v6;
use Test;

# A natively typed parameter is read-only, but `:$!attr` binds the attribute
# itself, which the body may then assign (#21784, from LibGit2's
# `submethod BUILD(uint32 :$!mode, ...) { $!mode = ... if $shared-group }`).

plan 6;

class C { has uint32 $.mode; submethod BUILD(uint32 :$!mode, :$g) { $!mode = 5 if $g } }
is C.new(:g).mode, 5, 'uint32 :$!mode then $!mode = ...';
is C.new(mode => 3).mode, 3, '... and the bound value stays without the assignment';

class D { has int $.n; submethod BUILD(int :$!n) { $!n += 1 } }
is D.new(n => 2).n, 3, 'int :$!n then $!n += 1';

class E { has num $.f; submethod BUILD(num :$!f = 1e0) { $!f = $!f * 2 } }
is E.new.f, 2e0, 'num :$!f';

class F { has str $.s; submethod BUILD(str :$!s = 'a') { $!s ~= 'b' } }
is F.new.s, 'ab', 'str :$!s';

throws-like 'sub f(int $x) { $x = 1 }', X::Assignment::RO::Comp,
    'a plain native parameter is still read-only';
