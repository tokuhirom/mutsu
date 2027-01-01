use v6;
use Test;

# `my $x := f($s)` in a sub: `$x` is the variable only when `f` hands its
# container back. Each sub is declared before or after its caller, and every
# shape runs at the top level and in a nested sub.

plan 26;

sub plain($x) { $x }
sub plain-rw-param($x is rw) { $x }
sub plain-raw-param($x is raw) { $x }
sub plain-sigilless(\x) { x }
sub plain-return($x is rw) { return $x }
sub answers-rw($x is rw) is rw { $x }
sub answers-raw(\x) is raw { x }
sub answers-return-rw($x is rw) { return-rw $x }

sub copy1($q) { my $s = 1; my $r := plain($s); $s = 2; "$r $s" }
sub copy2($q) { my $s = 1; my $r := plain-rw-param($s); $s = 2; "$r $s" }
sub copy3($q) { my $s = 1; my $r := plain-raw-param($s); $s = 2; "$r $s" }
sub copy4($q) { my $s = 1; my $r := plain-sigilless($s); $s = 2; "$r $s" }
sub copy5($q) { my $s = 1; my $r := plain-return($s); $s = 2; "$r $s" }
sub copy6($q) { my $s = 1; my $r := plain-later($s); $s = 2; "$r $s" }
is copy1(0), '1 2', 'a plain sub answers a value';
is copy2(0), '1 2', 'so does one with an `is rw` parameter';
is copy3(0), '1 2', 'one with an `is raw` parameter';
is copy4(0), '1 2', 'one with a sigilless parameter';
is copy5(0), '1 2', 'one that returns its parameter';
is copy6(0), '1 2', 'and one declared later';

sub same1($q) { my $s = 1; my $r := answers-rw($s); $r = 2; $s }
sub same2($q) { my $s = 1; my $r := answers-raw($s); $r = 2; $s }
sub same3($q) { my $s = 1; my $r := answers-return-rw($s); $r = 2; $s }
sub same4($q) { my $s = 1; my $r := rw-later($s); $r = 2; $s }
sub same5($q) { my $s = 1; my $r := multi-rw($s); $r = 2; $s }
is same1(0), 2, 'an `is rw` sub answers the variable';
is same2(0), 2, 'so does an `is raw` sub';
is same3(0), 2, 'one with `return-rw`';
is same4(0), 2, 'one declared later';
is same5(0), 2, 'and a `multi` candidate';

sub plain-later($x) { $x }
sub rw-later($x is rw) is rw { $x }
multi multi-rw(Str $x is rw) { $x }
multi multi-rw(Int $x is rw) is rw { $x }

# The nearest declaration of a name decides.
sub shadowed($q) {
    my sub plain($x is rw) is rw { $x }
    my sub user($q) { my $s = 1; my $r := plain($s); $r = 2; $s }
    user($q)
}
is shadowed(0), 2, 'an inner `is rw` sub hides a plain one of its name';

sub through-variable(&plain) { my $s = 1; my $r := plain($s); $r = 2; $s }
is through-variable(&answers-rw), 2, 'a `&` parameter hides the sub of its name';

sub through-local($q) {
    my &plain = &answers-rw;
    my $s = 1; my $r := plain($s); $r = 2; $s
}
is through-local(0), 2, 'and so does a `&` variable';

# Nested subs and native variables, as a JSON parser is written.
{
    my sub next-word(str $text, int $pos is rw) {
        my int $from = $pos;
        $pos = $pos + 1 while $pos < $text.chars && $text.substr($pos, 1) ne ',';
        my $word := $text.substr($from, $pos - $from);
        $pos = $pos + 1;
        $word
    }
    my sub words(str $text) {
        my int $pos = 0;
        my @found;
        while $pos < $text.chars {
            my $word := item-of($text, $pos);
            @found.push($word);
        }
        @found
    }
    my sub item-of(str $text, int $pos is rw) {
        my $item := next-word($text, $pos);
        $item
    }
    is words('a,bc,,d').join('|'), 'a|bc||d', 'native `is rw` positions go down two calls';
}
{
    my sub count(int $n is rw) { $n = $n + 1; $n }
    my sub twice($q) { my int $n = 5; my $a := count($n); my $b := count($n); "$a $b $n" }
    is twice(0), '6 7 7', 'an answer keeps its value while the variable moves on';
}
{
    my sub cell($x is rw) is rw { $x }
    my sub nested($q) { my $s = 1; my $r := cell($s); $r = 2; $s }
    my sub nested-none { my $s = 1; my $r := cell($s); $r = 2; $s }
    is nested(0), 2, 'a nested `is rw` sub answers the variable';
    is nested-none(), 2, 'also without a parameter';
}

sub grouped($q) { my $s = 1; my $r := (answers-rw($s)); $r = 2; $s }
is grouped(0), 2, 'a parenthesized call';
sub inside($q) { my $s = 1; my $r := plain(answers-rw($s)); $s = 2; "$r $s" }
is inside(0), '1 2', 'a plain sub around an `is rw` one answers a value';
sub around($q) { my $s = 1; my $r := answers-raw(answers-rw($s)); $r = 2; $s }
is around(0), 2, 'an `is raw` sub around an `is rw` one answers the variable';
sub refuses($q) { my $s = 1; my $r := plain($s); $r = 2; $s }
dies-ok { refuses(0) }, 'assigning to a bound value dies';
sub refuses-literal($q) { my $r := plain(1); $r = 2; $r }
dies-ok { refuses-literal(0) }, 'also when the sub was given a literal';
sub refuses-core($q) { my $r := chars("abc"); $r = 2; $r }
dies-ok { refuses-core(0) }, 'and for what a core routine answers';
sub refuses-increment($q) { my $s = 1; my $r := plain($s); $r++; $r }
dies-ok { refuses-increment(0) }, 'an increment dies too';

# The typed engine keeps the sub that binds a plain sub's answer, and only
# leaves the one whose answer may be the variable.
{
    my $code = q:to/END/;
        sub plain-below($q) { my $s = 1; my $r := below($s); $s = 2; "$r $s" }
        sub cell-below($q) { my $s = 1; my $r := cell($s); $r = 2; $s }
        sub below($x is rw) { $x }
        sub cell($x is rw) is rw { $x }
        plain-below(0); cell-below(0);
        END
    my %env = %*ENV;
    %env<MUTSU_TRIR_WHY> = '1';
    my $proc = run($*EXECUTABLE, '-e', $code, :out, :err, :%env);
    my $why = $proc.err.slurp(:close);
    $proc.out.slurp(:close);
    nok $why.contains('plain-below'), 'a bind to a plain answer runs in the typed engine'
        or diag $why;
}
