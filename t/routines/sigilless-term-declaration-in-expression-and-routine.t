use Test;

# A sigilless declaration that binds no container (`my \x = 5`, `my \x .= new`)
# is one term declaration (ADR-21128 slice 6, `Stmt::TermDeclGroup`): it
# declares the term in the enclosing scope, and as an expression it is the
# term's value.

plan 8;

my \five = 5;
is five, 5, 'a statement-level sigilless declaration declares its term';

is (my \three = 3), 3, 'in expression position it is the term value';
is three, 3, 'and the term stays declared in the enclosing scope';

sub triple { my \two = 2; two * 3 }
is triple(), 6, 'a sigilless declaration inside a routine';

my \obj .= new;
is obj.raku, 'Mu.new', 'my \x .= new declares the term';

# The term's initializer is the whole list, `(1, my $w = 2)`, as in rakudo.
my \v = 1, my $w = 2;
is v + $w, 4, 'a sigilless initializer takes the comma list with its declaration';

# A routine the BEGIN prologue compiles closes over the term.
my \answer = 42;
sub reads-answer { answer }
is reads-answer(), 42, 'a routine closes over a sigilless term';

# A pointy block reads it too.
is (-> { five + 1 })(), 6, 'a block reads a sigilless term of its outer scope';
