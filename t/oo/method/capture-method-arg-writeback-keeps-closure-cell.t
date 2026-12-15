use Test;

# Passing a closure's captured outer variable to a method with a `|c`
# capture parameter must not split the variable: a later assignment in the
# closure is seen by every reader (Stomp's `$buffer .= substr(...)` after
# `Grammar.subparse($buffer)` with `method subparse(|c) { nextwith(...) }`).

plan 5;

class B { method m(|c) { 1 } }
my $buffer = "AB";
my &f = -> { B.m($buffer); $buffer = "zz"; $buffer };
is f(), "zz", "closure sees its own assignment after a |c method call";
is $buffer, "zz", "outer scope sees the closure's assignment";

class A { method m($x) { 1 } }
class C is A { method m(|c) { nextwith(|c) } }
my $b2 = "AB";
my &g = -> { C.m($b2); $b2 = "yy"; $b2 };
is g(), "yy", "same through nextwith";
is $b2, "yy", "outer scope sees it through nextwith";

grammar P {
    token TOP { <[A..Z]>+ \n }
    method subparse(|c) { nextwith(|c) }
}
my @seen;
my $s = Supplier.new;
my $sup = supply {
    my $buf = '';
    whenever $s.Supply -> $data {
        $buf ~= $data;
        my $n = 0;
        while P.subparse($buf) -> $/ {
            emit ~$/;
            $buf .= substr($/.chars);
            last if ++$n > 3;
        }
    }
}
$sup.tap({ @seen.push: $_ });
$s.emit("AB\nCD\n");
is-deeply @seen, ["AB\n", "CD\n"], "subparse loop in a whenever consumes its buffer";
