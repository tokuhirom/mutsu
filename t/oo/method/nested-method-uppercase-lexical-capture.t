use Test;

# A `method` declared inside another method's body closes over that body's
# lexicals, an uppercase-named scalar (`my $Xb`) included: it is stored
# sigil-less like a type name, and the capture used to drop it as one.

plan 5;

class D {
    method m($v) { my $Xb = $v; method b { $Xb }; self.b }
    method n { self.b }
}
is D.new.m(3), 3, 'the nested method reads the uppercase scalar';
is D.new.n, 3, 'and keeps reading it from another method';

class E {
    method m($v) { my $Xc = $v; method c { $Xc++ }; self.c; self.c; $Xc }
}
is E.new.m(10), 12, 'writes through the nested method reach the enclosing scalar';

class F {
    method m { my $lc = 'low'; my $UC = 'up'; method g { "$lc $UC" }; self.g }
}
is F.new.m, 'low up', 'lowercase and uppercase scalars side by side';

class G {
    my class Inner { method v { 'inner' } }
    method m { my $T = Inner; method h { $T.v }; self.h }
}
is G.new.m, 'inner', 'an uppercase scalar holding a type object';
