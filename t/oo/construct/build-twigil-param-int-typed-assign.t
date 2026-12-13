use Test;

# A natively typed attribute-binding parameter (`uint32 :$!mode`) binds the
# attribute, which stays assignable in the body (LibGit2's
# `Git::Repository::InitOptions`, #21784). A plain natively typed parameter
# stays read-only. Checked against rakudo 2026.11.
plan 8;

class C { has uint32 $.mode; submethod BUILD(uint32 :$!mode, :$g) { $!mode = 5 if $g } }
is C.new(:g).mode, 5, 'a uint32 attribute parameter is assignable in BUILD';
is C.new(:mode(3)).mode, 3, 'and still binds the named argument';

class D {
    has int $.i; has num $.n; has str $.s; has uint8 $.u;
    submethod BUILD(int :$!i, num :$!n, str :$!s, uint8 :$!u) {
        $!i = 7; $!n = 1e0; $!s = 'x'; $!u = 200;
    }
}
my $d = D.new(:i(1), :n(2e0), :s<y>, :u(1));
is $d.i, 7, 'int';
is $d.n, 1e0, 'num';
is $d.s, 'x', 'str';
is $d.u, 200, 'uint8';

class F { has uint32 $.m; method set(uint32 $!m) { $!m++ } }
my $f = F.new; $f.set(4);
is $f.m, 5, 'a positional attribute parameter of a method too';

throws-like 'sub f(int $x) { $x = 3 }; f(1)', X::Assignment::RO::Comp,
    'a plain native parameter is still read-only';
