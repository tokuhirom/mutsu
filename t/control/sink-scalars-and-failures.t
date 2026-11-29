use Test;

# The sink-pop fast path answers payload-free words and built-in scalars
# (Int/Num/Str/Bool/Rat/FatRat/Complex) without the full sink. Pin that those
# sink to nothing, and that everything the full sink still owns -- a Failure,
# a user `sink` method, a lazy gather -- keeps its behaviour
# right next to them.

plan 7;

sub s() { "a" ~ "b" }
sub i() { 40 + 2 }
sub n() { 1.5e0 }
sub r() { 1/3 }
sub fr() { FatRat.new(1, 3) }
sub c() { 1+2i }
sub b() { True }

my $n = 0;
for ^3 {
    s(); i(); n(); r(); fr(); c(); b();
    $n++;
}
is $n, 3, 'sunk built-in scalars from calls are dropped without effect';

sub f() { fail "boom" }
throws-like { f(); 1 }, X::AdHoc, message => 'boom', 'a sunk Failure still explodes';

my $sunk = 0;
class Sinky { method sink() { $sunk++ } }
Sinky.new;
is $sunk, 1, 'a fresh instance with a user sink method still runs it';

my $ran = 0;
gather { $ran++; take 1 };
is $ran, 1, 'a sunk gather is still forced';

my $str-count = 0;
sub side() { $str-count++; "x" }
side() for ^5;
is $str-count, 5, 'a statement-modifier loop of Str-returning calls runs each call';

my @log;
sub logged($v) { @log.push($v); $v }
logged("s"); logged(7); logged(2.5);
is-deeply @log, ["s", 7, 2.5], 'sunk scalar results leave their side effects in order';

lives-ok { "literal".uc; 3.Num; 4.Rat; }, 'sunk method results on scalars live';
