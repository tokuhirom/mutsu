use v6;
use Test;

# The `is` and `does` traits of a class stub carry over to the declaration
# that completes it, as in rakudo (#21790, from ScaleVec::Network:
# `class ScaleVec::Goal does ScaleVec::Serialise::Map { ... }` before both are
# defined).

plan 8;

role R { ... }
class C does R { ... }
role R { method m { 42 } }
class C { }
is C.new.m, 42, 'a stub role named by a stub class is composed on completion';
ok C ~~ R, 'the completed class does the role';

role R2 { method z { 7 } }
class D does R2 { ... }
class D { }
is D.new.z, 7, 'a stub does of a complete role carries over';
ok D ~~ R2, '... and the class does it';

class P { method p { 'parent' } }
class E is P { ... }
class E { }
ok E ~~ P, 'a stub is carries over';
is E.new.p, 'parent', '... and the method is inherited';

role R3 { method r3 { 3 } }
class F does R2 { ... }
class F does R3 { }
is (F.new.z, F.new.r3).join(','), '7,3', 'stub and completing traits combine';

role R4 { method q { 'q' } }
class G does R4 { ... }
class G does R4 { }
is G.new.q, 'q', 'a trait repeated on completion is composed once';
