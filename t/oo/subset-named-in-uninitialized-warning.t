use Test;

# A method of a subset's type object warns about the subset, not its base type
# (#25190), and `$::E::a` is a variable, not the member of an enum.

plan 11;

subset Small of Int;
subset Smaller of Small;
subset Word of Str;
subset Short of Word;

sub warning(&code) {
    my $said = '';
    { code(); CATCH { default { $said = .message } }; CONTROL { when CX::Warn { $said = .message; .resume } } }
    $said.lines.head // '';
}

is warning({ Small.succ }), 'Use of uninitialized value of type Small in numeric context', 'succ';
is warning({ Small.pred }), 'Use of uninitialized value of type Small in numeric context', 'pred';
is warning({ Smaller.succ }), 'Use of uninitialized value of type Smaller in numeric context',
    'a subset of a subset';
is warning({ Word.uc }), 'Use of uninitialized value of type Word in string context.', 'uc';
is warning({ Short.chars }), 'Use of uninitialized value of type Short in string context.',
    'chars of a subset of a subset';
is (quietly Word.chars), 0, 'which answers 0';
is warning({ Str.uc }), 'Use of uninitialized value of type Str in string context.', 'Str itself';

enum E <a b>;
module N { our $a = E::a }
nok $::E::a.defined, '$::E::a is no member';
nok $::("E::b").defined, 'nor is $::("E::b")';
is ::("E::b"), b, '::("E::b") is';
is $::N::a, a, 'a variable that holds a member is read';
