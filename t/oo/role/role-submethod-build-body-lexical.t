use Test;

# A role's BUILD/TWEAK run by construction see the `my` variables the role
# body set up for the composing class, as the role's methods do (#21897).

plan 6;

role El {
    my %lookup = ::?CLASS.^attributes(:local).map({ .name.substr(2) => $_ });
    method lookup-keys { %lookup.keys.sort.List }
    submethod BUILD(*%args) {
        for %args.kv -> $k, $v { %lookup{$k}.set_value(self, $v) }
    }
}
class A does El { has $.a; }
class B does El { has $.b; has $.c; }

is A.lookup-keys, <a>, 'a method sees the body variable of its class';
is A.new(a => 1).a, 1, 'BUILD sets an attribute through the body variable';
my $b = B.new(b => 2, c => 3);
is ($b.b, $b.c), (2, 3), 'each composing class gets its own';

role P[$x] {
    my @seen = ::?CLASS.^attributes(:local).map(*.name);
    has @.at-tweak;
    submethod TWEAK { @!at-tweak = @seen }
}
class C does P[1] { has $.p; }
is C.new.at-tweak, ['$!p'], 'a parametric role TWEAK sees the body variable';

role Plain {
    has $.n;
    submethod BUILD(:$n) { $!n = $n * 2 }
}
class D does Plain { }
is D.new(n => 4).n, 8, 'a role BUILD without body variables still runs';
class E does Plain { my $unused = 1; method u { $unused } }
is E.new(n => 5).n, 10, 'also in a class with its own body variable';
