use lib 't/lib';
use Test;
use OwnPrefixUser;

# An own operator none of whose candidates takes the operand dies like any other
# multi, not as an operator nobody knows.

plan 16;

multi prefix:<qq0>(Str $x) { "S$x" }
multi postfix:<qq1>(Str $x) { "P$x" }
my $n = 5;

sub refused(&code, $name, $profile) {
    my $what = "$name of $profile";
    my $error = (try { code(); Nil }) // $!;
    isa-ok $error, X::Multi::NoMatch, $what;
    is $error.message.lines.head, "Cannot resolve caller {$name}($profile); none of these signatures matches:", "$what: message";
}

is qq0 "a", "Sa", 'a prefix with a match';
is "a"qq1, "Pa", 'a postfix with a match';
refused { qq0 $n }, 'prefix:<qq0>', 'Int:D';
refused { &postfix:<qq1>($n) }, 'postfix:<qq1>', 'Int:D';
refused { &prefix:<qq0>() }, 'prefix:<qq0>', '...';
refused { &postfix:<qq1>() }, 'postfix:<qq1>', '...';
refused { bc(5) }, 'prefix:<kk>', 'Int:D';
is bc("a"), "Sa", 'a module that extends the operator of another';

multi plain(Str $x) { }
refused { plain(|()) }, 'plain', '...';

sub prefix:<qq2>(Str $x) { $x }
throws-like { qq2 5 }, X::TypeCheck::Binding::Parameter, 'a literal operand of an only sub';
