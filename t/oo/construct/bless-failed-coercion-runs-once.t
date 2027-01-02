use MONKEY;
use Test;
# A coercion that fails in `bless` is tried once (#26116).

# What the program prints.
sub output(Str $program) {
    my $printed = '';
    my $out = class { method print(*@parts) { $printed ~= @parts.join; True }; method flush { }; method nl-out { "\n" } }.new;
    { my $*OUT = $out; EVAL $program }
    $printed
}

my @cases = (
    Q｢my class S { multi method COERCE(Numeric:D $n) { die "ambig $n" } }; my class A { has S() $.s }; { A.new(s => 0.5); CATCH { default { say .message } } }; say 1｣,
    Q｢my class S { multi method COERCE(Numeric:D $n) { die "ambig $n" } }; my role R { has S() $.s }; my class A does R { }; { A.new(s => 0.5); CATCH { default { say .message } } }; say 1｣,
    Q｢my class S { multi method COERCE(Numeric:D $n --> S) { die "ambig $n" } }; sub f(S() $x) { }; { f(0.5); CATCH { default { say .message } } }; say 1｣,
    Q｢my class S { multi method COERCE(Numeric:D $n --> S) { die "ambig $n" } }; { my S() $x = 0.5; CATCH { default { say .message } } }; say 1｣,
    Q｢my class S { multi method COERCE(Numeric:D $n --> S) { die "ambig $n" } }; sub f(--> S()) { 0.5 }; { f; CATCH { default { say .message } } }; say 1｣,
    Q｢my class S { method new($x) { die "nn $x" } }; { my S() $x = 0.5; CATCH { default { say .message } } }; say 1｣,
    Q｢my class S { multi method COERCE(Numeric:D $n --> S) { die "ambig $n" } }; { my S() @x = 0.5; CATCH { default { say .message } } }; say 1｣,
    Q｢my class S { method S() { die "ss" } }; my class T { }; { my T() $x = S.new; CATCH { default { say .message } } }; say 1｣,
    Q｢my class S { multi method COERCE(Numeric:D $n --> S) { die "ambig $n" } }; { S(0.5); CATCH { default { say .message } } }; say 1｣,
    Q｢my class A { has $.x = die "q" }; { A.new; CATCH { default { say .message } } }; say 1｣,
    Q｢my subset N of Int where { die "w" }; my class A { has N $.x }; { A.new(x => 3); CATCH { default { say .message } } }; say 1｣,
    Q｢my class S { multi method COERCE(Numeric:D $n) { die "ambig $n" } }; my role R { has S() $.s; method bless(*%a) { callsame } }; my class A does R { }; { A.new(s => 0.5); CATCH { default { say .message } } }; say 1｣,
    Q｢my class S { multi method COERCE(Numeric:D $n) { die "ambig $n" } }; my role R { has S() $.s; method bless(*%a) { self.Mu::bless(|%a) } }; my class A does R { }; { A.new(s => 0.5); CATCH { default { say .message } } }; say 1｣,
    Q｢my class S { multi method COERCE(Numeric:D $n) { die "ambig $n" } }; my role R { has S() $.s; method bless(*%a) { nextwith(|%a) } }; my class A does R { }; { A.new(s => 0.5); CATCH { default { say .message } } }; say 1｣,
    Q｢my class S { multi method COERCE(Numeric:D $n) { die "ambig $n" } }; my role R { has S() $.s; has $.i; submethod BUILD(:$!i) { } }; my class A does R { }; { A.new(s => 0.5); CATCH { default { say .message } } }; say 1｣,
    Q｢my class S { multi method COERCE(Numeric:D $n) { die "ambig $n" } }; my role R { has S() $.s; submethod TWEAK { 5 } }; my class A does R { }; { A.new(s => 0.5); CATCH { default { say .message } } }; say 1｣,
    Q｢my class S { multi method COERCE(Numeric:D $n) { die "ambig $n" } }; my role R { has S() $.s; has @.q; has %.z; has $!p = 5; has $.m = [1]; }; my class A does R { }; { A.new(s => 0.5); CATCH { default { say .message } } }; say 1｣,
    Q｢my class S { has $.v = 1; multi method COERCE(Numeric:D $n) { die "ambig $n" } }; my role R { has S() $.s = S.new; has S() $.t = S.new }; my class A does R { }; { A.new(s => 0.5); CATCH { default { say .message } } }; say 1｣,
    Q｢my class S { has $.v = 1; multi method COERCE(Numeric:D $n) { die "ambig $n" } }; my class A { has S() $.s = S.new; has S() $.t = S.new }; { A.new(s => 0.5); CATCH { default { say .message } } }; say 1｣,
);
my @expected = (
    "ambig 0.5\n1\n",
    "ambig 0.5\n1\n",
    "ambig 0.5\n1\n",
    "ambig 0.5\n1\n",
    "ambig 0.5\n1\n",
    "nn 0.5\n1\n",
    "ambig 0.5\n1\n",
    "Impossible coercion from 'S' into 'T': no acceptable coercion method found\n1\n",
    "ambig 0.5\n1\n",
    "q\n1\n",
    "w\n1\n",
    "ambig 0.5\n1\n",
    "ambig 0.5\n1\n",
    "ambig 0.5\n1\n",
    "1\n",
    "ambig 0.5\n1\n",
    "ambig 0.5\n1\n",
    "ambig 0.5\n1\n",
    "ambig 0.5\n1\n",
);

plan +@cases;
for @cases Z @expected -> ($program, $expected) {
    is output($program), $expected, $program.substr(0, 90);
}
