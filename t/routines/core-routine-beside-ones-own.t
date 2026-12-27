use Test;

# `&CORE::name` is the setting's routine, whatever the program or an import
# declares under that name (#25065).

plan 9;

sub head(|) { 'mine' }
sub abs(|) { 'mine' }
sub nope(|) { 'mine' }

is-deeply &CORE::head(1, (1, 2, 3)).List, (1,), 'a call of &CORE::head';
is-deeply CORE::<&head>(1, (1, 2, 3)).List, (1,), 'a call of CORE::<&head>';
my $head = &CORE::head;
is-deeply $head(2, (1, 2, 3)).List, (1, 2), 'the value';
is &CORE::abs(-1), 1, 'a method-like routine';
nok &CORE::abs === &abs, 'they are two routines';
ok &CORE::abs === &CORE::abs, 'and each is itself';
is head(1, (1, 2, 3)), 'mine', 'the program calls its own';
nok &CORE::nope.defined, 'the setting has no routine only the program declares';

# Test exports a routine `skip`.
is-deeply &CORE::skip(1, (1, 2, 3)).List, (2, 3), 'behind an imported one';
