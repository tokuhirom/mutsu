use Test;

plan 6;

# A BEGIN nested in a routine whose regex calls a token of a scope around it
# runs at parse time even when the token's pattern runs code or interpolates
# a variable of the scope: what the pattern reads is bound for the run as the
# BEGIN's own reads are (#20166). None of the routines is ever called.

my ($count, $interp, $array, $quant, $own, $param);

sub code-block {
    my $c = 0;
    my token ct { x { $c++ } };
    BEGIN { my $m = so 'xxx' ~~ /<ct>+/; $count = "$m $c" }
}
is $count, 'True 3', 'a code block updates a variable of the scope';

sub interpolates {
    my $w; BEGIN $w = 'ab';
    my token it { $w <?{ $w.chars == 2 }> };
    BEGIN $interp = ~('zab' ~~ /<it>/);
}
is $interp, 'ab', 'a token interpolating a variable of the scope, and asserting on it';

sub interpolates-array {
    my @alts; BEGIN @alts = <p q>;
    my regex ar { @alts+ };
    BEGIN $array = ~('ppqr' ~~ /<ar>/);
}
is $array, 'ppq', 'a regex interpolating an array of the scope';

sub quantifier-block {
    my $n; BEGIN $n = 3;
    my token qt { x ** {$n} };
    BEGIN $quant = ~('xxxxx' ~~ /<qt>/);
}
is $quant, 'xxx', 'a quantifier block reading a variable of the scope';

sub own-reads {
    my $seen = '';
    BEGIN { my token own { (y) { $seen ~= $0 } }; 'yy' ~~ /<own>+/; $own = $seen }
}
is $own, 'yy', 'a token the BEGIN declares reads a variable of the scope';

sub reads-param($p) {
    my token pt { x <?{ $p.defined }> };
    BEGIN $param = ('x' ~~ /<pt>/).so;
}
is $param, False, 'a parameter of the scope holds its type object';
