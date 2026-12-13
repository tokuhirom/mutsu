use Test;

# A wrapped user method runs its own chain once, and a built-in method's
# wrap chain reaches a user class only when the class does not declare the
# method itself (#12875: the built-in chain probe now asks the user-method
# question first).

plan 6;

class C { method m { "m" } }
C.^find_method('m').wrap(my method (|c) { "W(" ~ callsame() ~ ")" });
my $o = C.new;
is (^3).map({ $o.m }).join(","), "W(m),W(m),W(m)",
    'a wrapped user method runs its wrapper once per call';

class F is C { }
is F.new.m, "W(m)", 'a subclass inherits the wrapped user method';

Int.^find_method('is-prime').wrap(-> |c { "P" ~ callsame() });
is 7.is-prime, "PTrue", 'a wrapped built-in method runs its wrapper';

class D { method is-prime { "own" } }
is D.new.is-prime, "own", 'a user method of the same name skips the built-in chain';

class E is Int { }
is E.new(7).is-prime, "PTrue", 'a user subclass of the built-in inherits its chain';

class G { has $.n = 3; method is-prime { "G" ~ $!n } }
is G.new.is-prime, "G3", 'an attribute-reading user method skips the built-in chain';
