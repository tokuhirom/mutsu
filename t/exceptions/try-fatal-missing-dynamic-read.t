use Test;

# Reading a dynamic variable that no scope declares gives a Failure; inside
# a `try` (which is `use fatal` for its lexical scope) that Failure throws
# at once, so a CATCH sees X::Dynamic::NotFound. It used to stay a soft
# Failure (BDD::Behave's `try { $v = $*LET-RUNTIME.value($k) if
# $*LET-RUNTIME.defined; CATCH { die "Unknown let" } }`). Checked against
# rakudo.

plan 6;

ok !$*NOT-DECLARED-ANYWHERE.defined, 'outside a try the read is a soft Failure';

my $caught;
try {
    my $x = $*NOT-DECLARED-ANYWHERE.defined;
    CATCH { default { $caught = .^name } }
}
is $caught, 'X::Dynamic::NotFound', 'inside a try the read throws';

try { my @a = @*NOT-DECLARED-ARRAY }
is $!.^name, 'X::Dynamic::NotFound', 'an @-sigil dynamic throws there too';

$caught = Nil;
try { %*NOT-DECLARED-HASH; CATCH { default { $caught = .^name } } }
is $caught, 'X::Dynamic::NotFound', 'a %-sigil dynamic throws there too';

sub reader { $*NOT-DECLARED-ANYWHERE.defined }
is (try reader()), False, 'a routine called from the try reads it softly';

my $*DECLARED = 42;
is (try $*DECLARED), 42, 'a declared dynamic reads normally inside a try';
