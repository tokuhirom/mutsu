use Test;

# A specialized method body calling a Callable held in a private attribute
# (`&!f($x)`) remembers the attribute's slot for the receiver's layout. The
# remembered slot must never hand one receiver another's closure: each
# instance, a subclass instance, a role's attribute and a reassigned
# attribute all answer with their own closure.

plan 6;

class Calc {
    has &!f;
    submethod BUILD(:&!f) { }
    method one() { 1 }
    method set(&g) { &!f = &g }
    method run($x) {
        my $o = self.one;
        &!f($x * $o)
    }
}

class Sub-Calc is Calc { }

role Doubling {
    has &!d = -> $v { $v * 2 };
    method one() { 1 }
    method twice($x) { my $o = self.one; &!d($x * $o) }
}
class WithRole does Doubling { }

my $sq  = Calc.new(f => -> $v { $v * $v });
my $neg = Calc.new(f => -> $v { -$v });
my $sub = Sub-Calc.new(f => -> $v { $v + 100 });
my $r   = WithRole.new;

my @got;
for ^600 -> $k {
    @got.push($sq.run($k), $neg.run($k), $sub.run($k), $r.twice($k));
}
is-deeply @got[2396 .. 2399], (599 * 599, -599, 699, 1198), 'each receiver calls its own closure';
is $sq.run(7),  49,  'first instance';
is $neg.run(7), -7,  'second instance, same layout';
is $sub.run(7), 107, 'a subclass instance';
is $r.twice(7), 14,  "a role's attribute";
$sq.set(-> $v { $v - 1 });
is $sq.run(7), 6, 'a reassigned attribute is read afresh';
