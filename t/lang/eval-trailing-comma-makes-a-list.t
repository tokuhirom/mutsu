use Test;
use MONKEY-SEE-NO-EVAL;

# A trailing comma makes a one-element List whatever follows it: the end of the
# source, a statement modifier, or a declaration in front of it (#23340).

plan 17;

is-deeply (EVAL '1,'), (1,), 'a comma as the last character';
is-deeply (EVAL "1,\n"), (1,), 'then a newline';
is-deeply (EVAL '1, # c'), (1,), 'then a comment';
is-deeply (EVAL '1,;'), (1,), 'then a semicolon';
is-deeply (EVAL 'my $x = 5; 1,'), (1,), 'in the last statement';
is-deeply (EVAL '1,2,'), (1, 2), 'a longer list is not nested';
is-deeply (EVAL '(1,2),'), ((1, 2),), 'a List becomes the element of another';
is-deeply (EVAL 'a => 2,'), (:a(2),), 'a pair';
is-deeply (EVAL '1,if 1'), (1,), 'then a statement modifier';

is-deeply (EVAL 'my $x = 5,'), (5,), 'a declaration, then the end';
is-deeply (EVAL 'my $x = 5,;'), (5,), 'a declaration, then a semicolon';
is-deeply (do { my $x = 5, }), (5,), 'a declaration at the end of a block';
sub decl { my Int $x = 5, }
is-deeply decl, (5,), 'a typed declaration at the end of a routine';
sub stated { state $x = 5, }
is-deeply stated, (5,), 'a state declaration';
my $y = 7,;
is $y, 7, 'the declared scalar holds the value alone';

my @seen;
@seen.push(3),if 1;
is-deeply @seen, [3], 'the modifier runs the list';
my $i = 0;
$i++, while $i < 3;
is $i, 3, 'a loop modifier too';
