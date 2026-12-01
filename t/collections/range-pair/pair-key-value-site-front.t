use Test;

# `.key` / `.value` on a Pair in a variable run first at their call site, in
# front of every other method-call layer, and remember per registry method
# generation that no `augment` replaces the built-in row. Registry changes
# after such calls must still be honoured, and the call shapes the front
# leaves alone must still reach their own answers.

plan 11;

sub keys-of(@pairs) { my @k; for @pairs { @k.push: .key }; @k }
sub values-of(@pairs) { my @v; for @pairs { @v.push: .value }; @v }

my @pairs = a => 1, b => 2;
is-deeply keys-of(@pairs), ['a', 'b'], '.key before any augment';
is-deeply values-of(@pairs), [1, 2], '.value before any augment';

# An augment after the calls above changes the registry generation: the new
# Pair method is callable, and the same sites go on answering from the
# built-in row.
EVAL q:to/END/;
    use MONKEY-TYPING;
    augment class Pair { method both() { self.key ~ '=' ~ self.value } }
    END
is-deeply keys-of(@pairs), ['a', 'b'], '.key after an augment of Pair';
is-deeply values-of(@pairs), [1, 2], '.value after an augment of Pair';
is @pairs[0].both, 'a=1', 'the augmented Pair method';

# The other spellings at a `CallMethodMut` site keep their own paths.
my $p = 'x' => 42;
is $p.VAR.^name, 'Scalar', '.VAR is not the accessor';
is $p.value(), 42, '.value() with empty parens';
dies-ok { $p.value(1) }, '.value with an argument is not the accessor';
my $m = 'value';
is $p."$m"(), 42, 'a run-time method name';

# A method of the same name on a user class is not a Pair accessor.
class Box { has $.key = 'box-key'; has $.value = 'box-value' }
my $b = Box.new;
is $b.key, 'box-key', 'a user class .key';
is $b.value, 'box-value', 'a user class .value';
