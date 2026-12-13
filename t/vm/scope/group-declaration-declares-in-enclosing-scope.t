use Test;

# A group declaration -- the bare `my ($a, @b);`, or a comma list of plain
# declarations -- declares each element in the enclosing scope, and as an
# expression is the list of the declared variables (ADR-21128 slice 5,
# `Stmt::GroupDecl`).

plan 9;

# The bare group declaration declares every element in the enclosing scope.
my ($a, @b, %c);
$a = 1; @b.push(2); %c<k> = 3;
is "$a @b[] %c<k>", '1 2 3', 'a bare group declares its elements in the enclosing scope';

# As an expression it is the list of the declared variables.
is (my ($x, $y)).elems, 2, 'a group declaration in expression position is a list';
is (my $p = 1, my $q = 2).elems, 2, 'a comma list of declarations is a list of its variables';
is "$p $q", '1 2', 'the comma-listed declarations stay declared';

# A group declaration as a Z operand contributes its variables.
my @z = (my ($m, $n)) Z 1, 2;
is @z.elems, 2, 'a group declaration zips as the list of its variables';

# A subscript store through inline declarations.
(my $s = 2, my $t = 3)[1] = 99;
is "$s $t", '2 99', 'a subscript store through inline declarations assigns the element';

# A routine the BEGIN prologue compiles still sees a group-declared variable.
my ($seen);
sub reads-seen { $seen }
$seen = 42;
is reads-seen(), 42, 'a routine closes over a group-declared variable';

# In a package body, the declarations split from their run-time part.
module M {
    our ($u, $v);
    $u = 5;
}
is $M::u, 5, 'an our group in a package body is visible as a package variable';
ok $M::v === Any, 'the other element is declared but unassigned';
