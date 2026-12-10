use Test;

# A method's `|c` capture holds the caller's containers (ADR-19693 D1): a
# method argument carries no `VarRef` slot, so the capture finds the caller's
# variable through the call site's slot map. Relayed to an `is rw` parameter,
# the write reaches the caller, checked against the variable's type.

plan 8;

class D {
    method k(|c) { self.j(|c) }
    method j($x is rw) { $x = 42 }
    method ks(|c) { self.js(|c) }
    method js($x is rw) { $x = "s2" }
    method raw(*@a is raw) { @a[0] = 7 }
}

class W {
    method bump($n is rw) { $n++; 'bumped' }
}
W.^lookup('bump').wrap: -> \SELF, |c { callsame };

sub plain() { my $v = 1; D.k($v); $v }
is plain(), 42, 'a method capture relays the caller variable to is rw';

sub typed() {
    my Int $v = 1;
    D.ks($v);
    CATCH { default { return .^name } }
    $v
}
is typed(), 'X::TypeCheck::Assignment', 'the relayed write checks the variable type';

sub raw-slurpy() { my $v = 1; D.raw($v); $v }
is raw-slurpy(), 7, 'a method *@a is raw slurpy binds the caller variable';

{
    my $v = 1;
    D.k($v);
    is $v, 42, 'mainline caller';
}

sub closure-seen() {
    my $v = 1;
    my $c = { $v };
    D.k($v);
    $c()
}
is closure-seen(), 42, 'a closure over the caller variable sees the write';

sub twice() { my $v = 1; D.k($v); D.k($v); $v }
is twice(), 42, 'a second relay of the promoted variable';

sub wrapped() { my $v = 41; W.new.bump($v); $v }
is wrapped(), 42, 'callsame from a method wrapper writes the caller variable';
sub wrapped-closure() { my $v = 41; my $c = { $v }; W.new.bump($v); $c() }
is wrapped-closure(), 42, 'a closure sees the write through the method wrapper';
