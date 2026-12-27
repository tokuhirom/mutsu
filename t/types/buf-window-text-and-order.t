use Test;

# Windows outside a buffer, and the operators that read a `utf8` as text.

plan 17;

my $b = Buf.new(1, 2, 3);
{
    my $window = $b.subbuf(5, 1);
    isa-ok $window, Failure, '.subbuf past the end is a Failure';
    throws-like { $window.sink }, X::OutOfRange, 'an X::OutOfRange one';
}
is-deeply $b.subbuf(3), Buf.new, 'a window at the very end is empty';

throws-like { $b.subbuf-rw(5, 1) = Buf.new(9) }, X::TypeCheck::Assignment,
    'a store to a window past the end';
throws-like { $b.subbuf-rw(-1, 1) = Buf.new(9) }, X::TypeCheck::Assignment,
    'a store to a window before the start';
throws-like { subbuf-rw($b, 5, 1) = Buf.new(9) }, X::TypeCheck::Assignment,
    'the routine form';
is-deeply $b, Buf.new(1, 2, 3), 'the refused stores changed nothing';
$b.subbuf-rw(3, 0) = Buf.new(4);
is-deeply $b, Buf.new(1, 2, 3, 4), 'a store at the very end appends';

is-deeply "ab".encode x 2, "abab", 'a utf8 repeats as text';
ok "ab".encode ~~ "ab", 'a utf8 matches its text';
nok "ab".encode ~~ "ac", 'and no other';
throws-like { "a".encode cmp blob8.new(97) }, X::TypeCheck::Binding::Parameter,
    'cmp of a utf8 and a blob8';

for utf8, buf8 -> \type {
    throws-like { type.Int }, X::Parameter::InvalidConcreteness, "{type.^name}.Int";
}
throws-like { utf8 + 1 }, X::Parameter::InvalidConcreteness, 'utf8 + 1';
throws-like { Set + 1 }, X::Parameter::InvalidConcreteness, 'Set + 1';
throws-like { Bag == 1 }, X::Parameter::InvalidConcreteness, 'Bag == 1';
