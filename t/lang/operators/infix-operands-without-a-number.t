use Test;

# A Pair, a routine and an object without a numeric method have no `.Numeric`,
# `.Real` or `.Int`, so an operator that asks for one dies instead of working
# on 0 (#23295).

class Plain { }
class Numy { method Numeric { 2 } }
class Real-ish does Real { method Bridge { 2e0 } }

sub refuses(&code, Str $call, Str $name) {
    subtest $name, {
        plan 2;
        my $error;
        { my $got = code(); $got.Str; CATCH { default { $error = $_ } } }
        isa-ok $error, X::Multi::NoMatch, 'no candidate';
        ok ($error // '').Str.contains("Cannot resolve caller $call; none"), "asks for $call"
            or diag ($error // 'nothing thrown').Str;
    }
}

my $p = a => 1;
my $r = sub { };

for '+', '-', '*', '/', '**', 'gcd', 'lcm', '+&', '+|', '+^', '==', '!=', '=~=' -> $op {
    my &op = ::("\&infix:<$op>");
    refuses { op($p, 2) }, 'Numeric(Pair:D: )', "Pair $op 2";
    refuses { op(2, $p) }, 'Numeric(Pair:D: )', "2 $op Pair";
}
for '%', '%%', 'mod' -> $op {
    my &op = ::("\&infix:<$op>");
    refuses { op($p, 2) }, 'Real(Pair:D: )', "Pair $op 2";
    refuses { op(2, $p) }, 'Real(Pair:D: )', "2 $op Pair";
}

refuses { $p + 2 },    'Numeric(Pair:D: )', '$pair + 2';
refuses { 2 - $p },    'Numeric(Pair:D: )', '2 - $pair';
refuses { $p == 2 },   'Numeric(Pair:D: )', '$pair == 2';
refuses { $p == $p },  'Numeric(Pair:D: )', '$pair == $pair';
refuses { $p < 2 },    'Real(Pair:D: )',    '$pair < 2';
refuses { $p <=> 2 },  'Real(Pair:D: )',    '$pair <=> 2';
refuses { $p % 2 },    'Real(Pair:D: )',    '$pair % 2';
refuses { $p %% 2 },   'Real(Pair:D: )',    '$pair %% 2';
refuses { $p !%% 2 },  'Real(Pair:D: )',    '$pair !%% 2';
refuses { $p div 2 },  'Int(Pair:D: )',     '$pair div 2';
refuses { $p +| 2 },   'Numeric(Pair:D: )', '$pair +| 2';
refuses { "a" x $p },  'Int(Pair:D: )',     '"a" x $pair';
refuses { +$p },       'Numeric(Pair:D: )', '+$pair';
refuses { -$p },       'Numeric(Pair:D: )', '-$pair';
refuses { +^$p },      'Numeric(Pair:D: )', '+^$pair';
refuses { ^$p },       'Numeric(Pair:D: )', '^$pair';
refuses { $p.Numeric }, 'Numeric(Pair:D: )', '$pair.Numeric';
refuses { $p.Real },   'Real(Pair:D: )',    '$pair.Real';
refuses { $p.Int },    'Int(Pair:D: )',     '$pair.Int';
refuses { [+] $p, 2 }, 'Numeric(Pair:D: )', '[+] $pair, 2';
refuses { [<] $p, 2 }, 'Real(Pair:D: )',    '[<] $pair, 2';
refuses { my $q = $p; $q += 1 }, 'Numeric(Pair:D: )', '$pair += 1';
refuses { my %h = a => 1; %h X+= 1 }, 'Numeric(Pair:D: )', '%h X+= 1';

refuses { $r % 2 },    'Real(Sub:D: )',     'Sub % 2';
refuses { $r div 2 },  'Int(Sub:D: )',      'Sub div 2';
refuses { $r gcd 2 },  'Numeric(Sub:D: )',  'Sub gcd 2';
refuses { "a" x $r },  'Int(Sub:D: )',      '"a" x Sub';

refuses { Plain.new % 2 },   'Real(Plain:D: )', 'object % 2';
refuses { Plain.new %% 2 },  'Real(Plain:D: )', 'object %% 2';
refuses { Plain.new < 2 },   'Real(Plain:D: )', 'object < 2';
refuses { Plain.new <=> 2 }, 'Real(Plain:D: )', 'object <=> 2';
refuses { Plain.new div 2 }, 'Int(Plain:D: )',  'object div 2';
refuses { Plain.new gcd 2 }, 'Numeric(Plain:D: )', 'object gcd 2';

refuses { sum(($p,)) },         'Numeric(Pair:D: )',  'sum(($pair,))';
refuses { sum(%(a => 1)) },     'Numeric(Pair:D: )',  'sum(%hash)';
refuses { (1, $p).sum },        'Numeric(Pair:D: )',  '(1, $pair).sum';
refuses { (Plain.new, 1).sum }, 'Numeric(Plain:D: )', '(object, 1).sum';
refuses { sum(Plain.new, 1) },  'Numeric(Plain:D: )', 'sum(object, 1)';

throws-like { sum(a => 1) }, X::Multi::NoMatch, 'sum() takes no named argument';
throws-like { my $q = $p; $q++ }, X::Method::NotFound, :method<succ>, '$pair++';
throws-like { my $q = $p; $q-- }, X::Method::NotFound, :method<pred>, '$pair--';
throws-like { 2 xx $p }, X::Method::NotFound, :method<Num>, '2 xx $pair';
throws-like { 2 xx Plain.new }, X::Method::NotFound, :method<Num>, '2 xx object';
throws-like { say sum("a") }, X::Str::Numeric, 'sum("a")';
throws-like { say ("a", 1).sum }, X::Str::Numeric, '("a", 1).sum';
throws-like { say (1, "b").sum }, X::Str::Numeric, '(1, "b").sum';

is (Numy.new, 1).sum, 3, '.sum reads an object by its Numeric';
is [1, Numy.new].sum, 3, 'in an Array too';
is sum(Numy.new, 1), 3, 'and the routine form';
is (Real-ish.new, 1).sum, 3, '.sum reads a Real object by its Bridge';
my @holes; @holes[1] = Numy.new;
is @holes.sum, 2, 'a slot never assigned adds nothing';

refuses { /a/ + 1 }, 'Numeric(Regex:D: )', 'regex + 1';
refuses { Promise.new + 1 }, 'Numeric(Promise:D: )', 'promise + 1';
refuses { $p.sum }, 'Numeric(Pair:D: )', '$pair.sum';
refuses { Plain.new.sum }, 'Numeric(Plain:D: )', '$object.sum';
isa-ok "abc".sum, Failure, '.sum of a string that is no number is a Failure';
is Numy.new.sum, 2, '.sum of one object reads its Numeric';
class Listy { method list { 1, 2, 3 } }
is Listy.new.sum, 6, 'or its own `list`';

done-testing;
