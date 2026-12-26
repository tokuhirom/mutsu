use Test;
use MONKEY-SEE-NO-EVAL;

# A sub called through its code value reads the variables of the activation
# that declared it, and keeps reading the variable, not a copy (#23291).

plan 12;

sub make($base) {
    my %h = a => $base;
    my @a = $base, 2;
    my $s = $base;
    sub rebind { %h := { a => 'new' }; @a := [9]; $s := 77 }
    sub reader($again) {
        my $one = "%h<a> @a[0] $s";
        rebind() if $again;
        "$one | %h<a> @a[0] $s"
    }
    sub writer($v) { %h<a> = $v; @a[0] = $v; $s = $v; "%h<a> @a[0] $s" }
    &reader, &writer
}
my (&r, &w) = make(1);
my (&r2, &w2) = make(5);

is r(False), '1 1 1 | 1 1 1', 'reads its own activation';
is w(3), '3 3 3', 'writes it';
is r(False), '3 3 3 | 3 3 3', 'reads what was written';
is r2(False), '5 5 5 | 5 5 5', 'the other activation is another one';
is r(True), '3 3 3 | new 9 77', 'a rebind while the sub runs is seen';
is r(False), 'new 9 77 | new 9 77', 'and stays';
is r2(False), '5 5 5 | 5 5 5', 'only there';

sub outer {
    my %memo;
    my $calls = 0;
    sub postfix:<!>($n) {
        if %memo{$n}:exists { return %memo{$n} }
        $calls++;
        %memo{$n} = [*] 1 .. $n;
        return %memo{$n}
    }
    my @r = <3! 3! 4!+3!>.map({ .EVAL });
    @r, %memo.elems, $calls
}
for ^2 {
    is-deeply outer(), ([6, 6, 30], 2, 2), 'an EVAL calls it';
}

is-deeply (^3).hyper(:batch(1)).map({
    my %q = k => $_;
    sub g { %q<k>++; %q<k> }
    my &z = &g;
    z() + z()
}).List, (3, 5, 7), 'on worker threads';

my \cells = (my $x = 1, Nil, my $y = 2);
my @copy = cells.map({ $_ }).Array;
$x = 10;
is-deeply @copy, [1, Any, 2], '.Array of a Seq holds values, not the containers';
is-deeply ((1, 2), (3, 4)).Seq.flat.Array, [1, 2, 3, 4], '.flat of a Seq of lists';
