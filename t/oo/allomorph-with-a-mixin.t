use Test;

# An allomorph with something mixed in stays an allomorph: both halves answer
# (#23531).

plan 34;

my $v = <0x1F> but True;
is $v.^name.subst(/\d+/, 'N'), 'IntStr+{<anon|N>}', 'the type name keeps IntStr';
like $v.raku, /^ 'IntStr+{' .* '}.new(31, "0x1F")' $/, '.raku names both halves';
like $v.WHICH.Str, /^ 'IntStr+{' .* '|Int|31|Str|0x1F' $/, 'so does .WHICH';
ok $v ~~ Str, 'it is a Str';
ok $v ~~ Int, 'and an Int';
ok $v ~~ IntStr, 'and an IntStr';
ok $v ~~ Allomorph, 'and an Allomorph';
nok $v ~~ Bool, 'the mixed-in value does not make it a Bool';
nok $v.does(Bool), 'nor does .does say so';
ok $v === <0x1F>, '=== compares the halves';
ok <0x1F> === $v, '=== the other way round';
nok $v === <31>, '=== sees another string half';
is $v.Int.^name, 'Int', '.Int is a plain Int';
is $v.fmt('%d'), '31', 'it formats as a number';

sub takes-str(Str $x) { "str $x" }
sub takes-intstr(IntStr $x) { "intstr $x" }
is takes-str($v), 'str 0x1F', 'it binds to a Str parameter';
is takes-intstr($v), 'intstr 0x1F', 'and to an IntStr one';

my IntStr $typed = <5> but False;
is $typed.Str, '5', 'an IntStr variable takes it';
nok $typed.Bool, 'and the mixed-in value answers';

role R { method z { 7 } }
my $r = <0x1F> but R;
is $r.z, 7, 'a role method answers';
is $r.uc, '0X1F', '.uc reads the string half';
is $r.lc, '0x1f', '.lc';
is $r.chars, 4, '.chars';
is $r.flip, 'F1x0', '.flip';
is $r.comb.elems, 4, '.comb';
is $r.ords, (48, 120, 49, 70), '.ords';
is $r + 1, 32, 'arithmetic reads the number';
is $r.pred, 30, 'so does .pred';
is $r.raku, 'IntStr+{R}.new(31, "0x1F")', '.raku names the role';
is $r.map(*.^name).head, 'IntStr+{R}', '.map sees the value itself';
is set($r, <0x1F>).elems, 2, 'its .WHICH differs from the plain one';

role Upper { method uc { 'mine' } }
is (<0x1F> but Upper).uc, 'mine', 'a role method hides the string half';

is (<1.50> but True).chars, 4, 'a RatStr keeps its string';
is (<1e3> but True).^name.substr(0, 6), 'NumStr', 'a NumStr its name';
nok (1 but "x") ~~ Str, 'a plain Int with a Str mixed in is no Str';
