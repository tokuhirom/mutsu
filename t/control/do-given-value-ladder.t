# A `do given` whose value is used runs as jumps, like the statement `given`.
# Each shape runs 230 times, so the interpreted and the compiled bodies both
# answer: a line has the first answer, the last one and how many differ.
# (TAP by hand: `use Test` keeps some of the compiled paths off.)
sub u($v) { $v ~ 'u' }; sub sc { succeed 99 }; sub pr { proceed }; subset P of Int where * > 50;
class T { has $.a = 4; has @.l = 1,2; 
 method lit($x) { do given $x { when 1 { 10 }; when 2 { 20 }; default { 30 } } }
 method ty($x) { do given $x { when Int { "I$_" }; when Str { "S$_" }; default { 'D' ~ .raku } } }
 method call($x) { my $r = do given $x { when P { u 'p' }; when 1 { u(1) }; default { u($_) } }; $r ~ '!' }
 method suc($x) { my $r = do given $x { when 1 { sc(); 5 }; default { 6 } }; $r }
 method pro($x) { my $r = do given $x { when 1 { pr(); 5 }; when Int { 'int' }; default { 6 } }; $r }
 method attr { do given $!a { when 4 { $!a = 5; 'four' }; default { $!a = 4; 'other' } } }
 method nest($x, $y) { do given $x { when 1 { do given $y { when 1 { '11' }; default { '1d' } } }; default { given $y { when 1 { 'd1' }; default { 'dd' } } } } }
 method pre($x) { do given $x { my $k = $_ * 2; when 4 { $k + 1 }; default { $k } } }
 method ret($x) { my $r = do given $x { when 1 { return 'early' }; default { 'late' } }; "r$r" }
 method lst($x) { my @r = do given $x { when 1 { 1, 2, 3 }; default { () } }; @r.elems }
 method slp($x) { [do given $x { when 1 { |(1, 2) }; default { Empty } }].elems }
 method ite($x) { do given $x { when 1 { if $x == 1 { 'if' } }; default { if False { 1 } } } }
 method nilv($x) { my $r = do given $x { when 1 { }; default { Nil } }; $r.raku }
 method dcl($x) { do given $x { when 1 { my $z = 7 }; default { my @q = 1, 2; } } }
 method st($x) { do given $x { when 1 { state $n = 0; ++$n }; default { 0 } } }
 method wr($x is copy) { my $r = do given $x { when 1 { $_ = 5; $x }; default { $_++; $x } }; $r }
 method dynv($x) { do given $x { when 1 { my $*D = 3; $*D }; default { 1 } } }
 method rx($x) { do given $x { when /(\d)/ { ~$0 }; default { 'n' } } }
 method ptr($x) { do given $x -> $p { when 1 { "p$p" }; default { "q$p" } } }
 method clo($x) { my &f = do given $x { when 1 { -> { "c$_" } }; default { -> { 'd' } } }; f() }
 method lp($x) { my $t = 0; for 1..4 -> $i { $t += do given $i { when 2 { next }; when 3 { last }; default { 10 } } }; $t }
 method elem($i) { do given @!l[$i] { when 1 { $_ = 1; 'one' }; default { 'def' } } }
 method outer($x) { given 'top' { my $r = do given $x { when 1 { 'in' }; default { $_ } }; $r ~ $_ } }
 method arg($x) { u(do given $x { when 1 { 'a' }; default { 'b' } }) }
 method inter($x) { "<{do given $x { when 1 { 'a' }; default { $_ } }}>" }
 method op($x) { 1 + (do given $x { when 1 { 2 }; default { 3 } }) * 2 }
 method fat($x) { my $r = try { do given $x { when 1 { die 'x' }; default { 3 } } }; $r // 'undef' }
 method rw($x) is rw { do given $x { when 1 { $!a }; default { $!a } } }
}
sub tail-sub($x) { do given $x { when 1 { 'one' }; when Str { .uc }; default { 'other' } } }
sub with-array(@a) { do given @a { when .elems > 2 { .push(0); 'long' }; default { .elems } } }
sub declared($x) { my $r = do given my $y = $x { when 1 { $y }; default { $_ ~ 'z' } }; $r ~ $y }
sub in-map($x) { (1, 2, 3).map({ do given $_ { when $x { 'hit' }; default { $_ * 2 } } }).join(',') }
sub gathered($x) { (gather do given $x { when 1 { take 'a'; take 'b' }; default { take $_ } }).join(',') }
sub shadow($x) { my $v = 'out'; my $r = do given $x { when 1 { my $v = 'in'; $v }; default { $v } }; $r ~ $v }
sub dies($x) { my $r = (try do given $x { when 1 { die 'boom' }; default { 'fine' } }) // $!.message; $r ~ $_.raku given 9 }
sub chained($x) { do given $x { when 1 | 4 { 'few' }; when /a/ { 'letter' }; default { 'many' } } }
my $t = T.new;
sub probe(&b) { my @s; for ^230 { my $r = try b(); @s.push($! ?? 'E' ~ $!.^name !! $r.raku) }
    @s.head ~ ' ' ~ @s.tail ~ ' ' ~ @s.unique.elems }
my @got;
for <lit ty call suc pro pre ret lst slp ite nilv dcl st wr dynv rx ptr clo lp outer arg inter op fat> -> $m { for 1, 4, 'a3' -> $a { @got.push("$m $a " ~ probe({ $t."$m"($a) })) } }
for 1, 4, 'a3' -> $a {
    @got.push("tail-sub $a " ~ probe({ tail-sub($a) }));
    @got.push("declared $a " ~ probe({ declared($a) }));
    @got.push("in-map $a " ~ probe({ in-map($a) }));
    @got.push("gathered $a " ~ probe({ gathered($a) }));
    @got.push("shadow $a " ~ probe({ shadow($a) }));
    @got.push("dies $a " ~ probe({ dies($a) }));
    @got.push("chained $a " ~ probe({ chained($a) }));
}
@got.push('attr ' ~ (^4).map({ $t.attr }).join(','));
@got.push('nest ' ~ ((1,1),(1,2),(2,1),(2,2)).map({ $t.nest(|$_) }).join(','));
@got.push('elem ' ~ $t.elem(0) ~ $t.elem(1) ~ $t.l.raku);
my @arr = 1, 2, 3; @got.push('array ' ~ with-array(@arr) ~ with-array([1]) ~ @arr.raku);
try { $t.rw(1) = 77 }; @got.push('rw ' ~ $t.a);
my $w = 5; my $z = do given $w { when 5 { $_ = 6; 'set' }; default { 'no' } }; @got.push("mainline $z$w");

my @expected = q:to/END/.lines;
lit 1 10 10 1
lit 4 30 30 1
lit a3 30 30 1
ty 1 "I1" "I1" 1
ty 4 "I4" "I4" 1
ty a3 "Sa3" "Sa3" 1
call 1 "1u!" "1u!" 1
call 4 "4u!" "4u!" 1
call a3 "a3u!" "a3u!" 1
suc 1 99 99 1
suc 4 6 6 1
suc a3 6 6 1
pro 1 "int" "int" 1
pro 4 "int" "int" 1
pro a3 6 6 1
pre 1 2 2 1
pre 4 9 9 1
pre a3 EX::Str::Numeric EX::Str::Numeric 1
ret 1 "early" "early" 1
ret 4 "rlate" "rlate" 1
ret a3 "rlate" "rlate" 1
lst 1 3 3 1
lst 4 0 0 1
lst a3 0 0 1
slp 1 2 2 1
slp 4 0 0 1
slp a3 0 0 1
ite 1 "if" "if" 1
ite 4 Empty Empty 1
ite a3 Empty Empty 1
nilv 1 "Any" "Any" 1
nilv 4 "Any" "Any" 1
nilv a3 "Any" "Any" 1
dcl 1 7 7 1
dcl 4 $[1, 2] $[1, 2] 1
dcl a3 $[1, 2] $[1, 2] 1
st 1 1 1 1
st 4 0 0 1
st a3 0 0 1
wr 1 5 5 1
wr 4 5 5 1
wr a3 "a4" "a4" 1
dynv 1 3 3 1
dynv 4 1 1 1
dynv a3 1 1 1
rx 1 "1" "1" 1
rx 4 "4" "4" 1
rx a3 "3" "3" 1
ptr 1 "q1" "q1" 1
ptr 4 "q4" "q4" 1
ptr a3 "qa3" "qa3" 1
clo 1 "c1" "c1" 1
clo 4 "d" "d" 1
clo a3 "d" "d" 1
lp 1 10 10 1
lp 4 10 10 1
lp a3 10 10 1
outer 1 "intop" "intop" 1
outer 4 "4top" "4top" 1
outer a3 "a3top" "a3top" 1
arg 1 "au" "au" 1
arg 4 "bu" "bu" 1
arg a3 "bu" "bu" 1
inter 1 "<a>" "<a>" 1
inter 4 "<4>" "<4>" 1
inter a3 "<a3>" "<a3>" 1
op 1 5 5 1
op 4 7 7 1
op a3 7 7 1
fat 1 "undef" "undef" 1
fat 4 3 3 1
fat a3 3 3 1
tail-sub 1 "one" "one" 1
declared 1 "11" "11" 1
in-map 1 "hit,4,6" "hit,4,6" 1
gathered 1 "a,b" "a,b" 1
shadow 1 "inout" "inout" 1
dies 1 "boom9" "boom9" 1
chained 1 "few" "few" 1
tail-sub 4 "other" "other" 1
declared 4 "4z4" "4z4" 1
in-map 4 "2,4,6" "2,4,6" 1
gathered 4 "4" "4" 1
shadow 4 "outout" "outout" 1
dies 4 "fine9" "fine9" 1
chained 4 "few" "few" 1
tail-sub a3 "A3" "A3" 1
declared a3 "a3za3" "a3za3" 1
in-map a3 "2,4,6" "2,4,6" 1
gathered a3 "a3" "a3" 1
shadow a3 "outout" "outout" 1
dies a3 "fine9" "fine9" 1
chained a3 "letter" "letter" 1
attr four,other,four,other
nest 11,1d,d1,dd
elem onedef[1, 2]
array long1[1, 2, 3, 0]
rw 77
mainline set6
END
say "1..{@expected.elems}";
for @expected.kv -> $i, $e {
    say @got[$i] eq $e ?? "ok {$i + 1} - $e" !! "not ok {$i + 1} - expected $e, got @got[$i]";
}
