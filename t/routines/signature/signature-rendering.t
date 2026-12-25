use Test;

# `.gist` / `.raku` of a Signature and a Parameter, and the signatures that
# dispatch errors list. The expected texts are rakudo's (#23876).

plan 42;

sub sig($code) { $code.signature }

# A nameless parameter: `.gist` leaves the `$` out after a word character.
is sig(sub (Int, Str:D, $, @, Int %) {}).gist, '(Int, Str:D, $, @, Int %)', 'gist of nameless parameters';
is sig(sub (Int, Str:D, $, @, Int %) {}).raku, ':(Int $, Str:D $, $, @, Int %)', 'raku of nameless parameters';
is sig(sub (Array[Int], Int(Str)) {}).gist, '(Array[Int] $, Int(Str) $)', 'the $ stays after ] and )';
is sig(sub (Int $ is rw, Int $ where 4, Int = 3) {}).gist,
    '(Int $ is rw, Int $ where { ... }, Int $ = 3)', 'the $ stays before a suffix';
is sig(sub (Int \, \, Mu \) {}).gist, '(Int, $, Mu)', 'a nameless sigilless parameter';
is sig(sub (+, *@, **@, *%) {}).raku, ':(+$, *@, **@, *%)', 'nameless slurpies';
is sig(sub (+@, |) {}).raku, ':(+@, |)', 'nameless +@ and a capture';
is sig(sub ($x (Int, $y)) {}).gist, '($x (Int $, Any $y))', 'the $ stays in a sub-signature';

# The type an untyped parameter has is left out: Any in a routine, Mu elsewhere.
is sig(sub ($a, Any $b, Mu $c, :$d, Any :$e) {}).gist, '($a, $b, Mu $c, :$d, :$e)', 'a sub leaves Any out';
is sig(-> $a, Any $b, Mu $c, :$d {}).gist, '($a, Any $b, $c, :$d)', 'a block leaves Mu out';
is :($a, Any $b, Mu $c).gist, '($a, Any $b, $c)', 'a literal leaves Mu out';
is :($a, Any $b, Mu $c where 5).gist, '($a, Any $b, $c where { ... })', 'so does one with a constraint';
is sig(sub ($x (Any $a, $b, Mu $c, @e, :$d)) {}).gist,
    '($x (Any $a, Any $b, $c, @e, Any :$d))', 'a sub-signature of a sub';
is sig(-> $x (Any $a, $b, Mu $c) {}).gist, '($x (Any $a, $b, $c))', 'a sub-signature of a block';
is sig(sub (&f:(Any $a, $b, Mu $c)) {}).gist, '(&f:(Any $a, $b, $c))', 'the signature of a callback';
is sig(sub { $^a; $:b; @^c }).gist, '(Mu $a, @c, Mu :$b!)', 'placeholders in a sub';
is sig({ $^a; $:b }).gist, '($a, :$b!)', 'placeholders in a block';
is-deeply sig(-> $a, Any $b {}).params.map(*.type).List, (Mu, Any), '.type in a block';
is-deeply sig(sub ($a, Mu $b) {}).params.map(*.type).List, (Any, Mu), '.type in a sub';

# Coercions and subsets.
subset Big of Int where * > 10;
subset Three where 3;
is sig(sub (Int() $a, Int:D() $b, Int() @c) {}).gist, '(Int(Any) $a, Int:D(Any) $b, Int(Any) @c)', 'coercions';
is sig(sub (Big $x, Big, Big:D $y, UInt $z, UInt) {}).gist,
    '(Int $x where { ... }, Big, Int:D $y where { ... }, Int $z where { ... }, UInt)', 'subsets';
is sig(sub (Three $q, Three) {}).gist, '($q where { ... }, $ where { ... })', 'a subset of Any';
is sig(sub (Big $v is rw, Big $d = 40) {}).gist,
    '(Int $v is rw where { ... }, Int $d where { ... } = 40)', 'a subset with a trait and a default';
is sig(sub (\y = 5) {}).gist, '(\y = 5)', 'the default of a sigilless parameter';

# Return types.
is :(--> Mu).gist, '()', '--> Mu is not written';
is :(Int --> Any).gist, '(Int --> Any)', '--> Any is';
is sig(sub (Int --> Int()) {}).gist, '(Int --> Int(Any))', 'a coercion as the return type';

# Named parameters.
is sig(sub (:$a (Int $x), :b($c) (Int $d), :g(:h($i)), Int :k($l)!) {}).gist,
    '(:$a (Int $x), :b($c) (Int $d), :g(:h($i)), Int :k($l)!)', 'renamed and unpacked named parameters';
is sig(sub (:$a (Int $x), :b($c), :g(:h($i))) {}).params.map(*.name).join(' '), '$a $c $i', '.name of them';

# Invocants.
class A {
    method m(Int) {}
    method s(\S: Int) {}
    method c(|c) {}
    multi method n(Int) {}
    multi method n(Any $x, Mu $y, *@r) {}
    multi method n(A:D: Str $x --> Int) {}
}
is A.^lookup('m').signature.gist, '(A $:: Int, *%_)', 'a method';
is A.^lookup('s').signature.gist, '(\S:: Int, *%_)', 'a sigilless invocant';
is A.^lookup('c').signature.gist, '(A $:: |c)', 'a capture takes the named arguments';
is (method ($x) {}).signature.gist, '(Mu $:: $x, *%_)', 'a method literal';

# Parameter.
is sig(sub (Int, Any $x, Mu $w, $q ($v), :$z (Int $k), :b($c)) {}).params.map(*.raku).join(' | '),
    'Int $ | $x | Mu $w | $q (Any $v) | :$z (Int $k) | :b($c)', 'Parameter.raku';
is sig(sub (Int(), ::T, UInt, UInt $u) {}).params.map(*.gist).join(' | '),
    'Int(Any) $ | ::T  $ | UInt | Int $u where { ... }', 'Parameter.gist';

# Routines.
like (sub (Int, Str $x) {}).raku, /^ 'sub (Int $, Str $x) { #`(Sub|'/, 'Sub.raku';
like (method (Int) {}).raku, /^ 'method (Mu $:: Int $, *%_) { #`(Method|'/, 'Method.raku';
like (my submethod sm(Int) {}).raku, /^ 'submethod sm (Mu $:: Int $, *%_) { #`(Submethod|'/, 'Submethod.raku';

# Errors.
sub message(&code) { try code(); $!.message }
multi f(Int) {}
multi f(Int, 3) {}
multi f(Str $x, "a", :$k!) {}
multi f(Any $x, Mu $y, @z) {}
multi f(Big $x, Big, $) {}
my $n = 4e0;
is message({ f($n) }).lines.skip.map(*.trim).join(' | '),
    '(Int) | (Int, 3) | (Str $x, "a", :$k!) | ($x, Mu $y, @z) | (Int $x where { ... }, Big, $)',
    'the candidates of a sub';
is message({ A.new.n($n) }).lines.skip.map(*.trim).join(' | '),
    '(A $:: Int, *%_) | (A $:: $x, Mu $y, *@r, *%_) | (A:D $:: Str $x, *%_ --> Int)',
    'the candidates of a method';
is message({ EVAL 'sub g(Any $x, Int, @ --> Int) {}; g(1, "x", 3)' }).lines.first(*.contains('declared')),
    'Calling g(Int, Str, Int) will never work with declared signature ($x, Int, @ --> Int)',
    'a refuted call of a sub';

# Signature.new
is Signature.new(:params(sig(sub ($x, Int, Mu $z) {}).params)).raku, ':(Any $x, Int $, $z)', 'Signature.new';
