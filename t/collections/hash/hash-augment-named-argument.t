use Test;
use MONKEY-TYPING;

plan 2;

augment class Hash {
    method merge(Hash:D: %other, Bool:D :$positional-append = True) {
        $positional-append
    }
}

my %source;
my %other;
ok %source.merge(%other), 'the augmented method receives its default named value';
nok %source.merge(%other, :!positional-append),
    'a named value reaches an augmented Hash method on a variable receiver';
