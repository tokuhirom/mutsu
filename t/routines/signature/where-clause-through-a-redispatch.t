use Test;

# A call that reaches a method through `callsame`, `callwith`, `nextsame`,
# `nextwith`, a wrapper or a qualified name asks the method's `where` clause
# every time, also once earlier calls passed it.

class A {
    method m($x where * > 0) { $x }
    method b($x where { $_ > 0 }) { $x }
    method p(Int $x where $x > 0) { $x }
    method s($x where .so) { $x }
    method v($x where * > 0) { $x * 2 }
}

sub refused(&call, @good, @want, $bad, $what) {
    my @got;
    @got.push: call($_ + 0) for @good;
    is-deeply @got, @want, "$what: accepted";
    throws-like { call($bad) }, X::TypeCheck::Binding::Parameter, "$what: refused";
    is-deeply call(@good[0]), @want[0], "$what: accepted after a refusal";
}

my @good = 1, 2, 3, 4, 5;
my @want = 1, 2, 3, 4, 5;

class Same is A {
    method m($x) { callsame }
    method b($x) { callsame }
    method p($x) { callsame }
    method s($x) { callsame }
}
my $same = Same.new;
refused { $same.m($^x) }, @good, @want, -1, 'callsame, where * > 0';
refused { $same.b($^x) }, @good, @want, -1, 'callsame, where { $_ > 0 }';
refused { $same.p($^x) }, @good, @want, -1, 'callsame, where $x > 0';
refused { $same.s($^x) }, @good, @want, 0, 'callsame, where .so';

class With is A { method m($x) { callwith($x - 1) } }
my $with = With.new;
refused { $with.m($^x) }, [2, 3, 4, 5], [1, 2, 3, 4], 1, 'callwith';

class NextSame is A { method m($x) { nextsame } }
my $next = NextSame.new;
refused { $next.m($^x) }, @good, @want, -1, 'nextsame';

class NextWith is A { method m($x) { nextwith($x - 1) } }
my $next-with = NextWith.new;
refused { $next-with.m($^x) }, [2, 3, 4, 5], [1, 2, 3, 4], 1, 'nextwith';

class Qualified is A { method m($x) { self.A::m($x) } }
my $qualified = Qualified.new;
refused { $qualified.m($^x) }, @good, @want, -1, 'a qualified call';

my $mixed = A.new but role { method m($x) { callsame } };
refused { $mixed.m($^x) }, @good, @want, -1, 'callsame of a mixed-in role';

my $a = A.new;
my $handle = A.^lookup('v').wrap(-> |c { callsame });
refused { $a.v($^x) }, @good, [2, 4, 6, 8, 10], -1, 'callsame of a wrapper';
A.^lookup('v').unwrap($handle);
$handle = A.^lookup('v').wrap(-> $self, $x { callwith($self, $x - 1) });
refused { $a.v($^x) }, [2, 3, 4], [2, 4, 6], 1, 'callwith of a wrapper';
A.^lookup('v').unwrap($handle);
refused { $a.v($^x) }, @good, [2, 4, 6, 8, 10], -1, 'after unwrap';

done-testing;
