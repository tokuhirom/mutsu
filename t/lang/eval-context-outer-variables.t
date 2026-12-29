use Test;

# `EVAL $code, context => CALLER::` sees the variables of the scopes around the
# frame the context names, not only those its code mentions (#25443).

plan 20;

sub ev($code) { EVAL $code, context => CALLER:: }

my $far = 2;
sub reader { my $own = 1; ev '$far' }
is reader(), 2, 'a variable around the routine that it does not mention';
sub writer { ev '$far = 5' }
writer();
is $far, 5, 'an assignment reaches it';
sub nested { sub deeper { ev '$far + 1' }; deeper() }
is nested(), 6, 'from two routines further in';

my @list = 1, 2;
my %hash = a => 1;
sub containers { ev '@list.push(3); %hash<b> = 2; 1' }
containers();
is-deeply @list, [1, 2, 3], 'an array';
is-deeply %hash, {a => 1, b => 2}, 'a hash';

my $seen = 1;
class C { method m { ev '$seen++' } }
C.m;
is $seen, 2, 'from a method';
my &block = { ev '$seen++' };
block();
is $seen, 3, 'from a block';

my $name = 'outer';
sub rename { ev '$name = "changed"' }
sub with-own { my $name = 'own'; rename(); $name }
is with-own(), 'own', "a caller's variable of the same name keeps its value";
is $name, 'changed', 'the variable around the routine changes';

my $ran = 0;
sub thrower { throws-like '$ran = 1; die "x"', X::AdHoc }
thrower();
is $ran, 1, 'throws-like in a routine';

my Int $n = 2;
sub refused { try ev '$n = "a"'; $! }
isa-ok refused(), X::TypeCheck::Assignment, 'the type of an outer variable is checked';
is $n, 2, 'a refused assignment leaves it';

# The routine that takes the context is declared before the variable.
sub early($code) { EVAL $code, context => CALLER:: }

my $late = 3;
early '$late = 5; 1';
is $late, 5, 'a variable declared after the routine';

my &step;
early '&step = { $late++ }; $late = 7';
step();
is $late, 8, 'a closure of the snippet and the caller share the variable';
$late = 20;
step();
is $late, 21, 'in both directions';

my Int $typed = 2;
throws-like { early '$typed = "a"' }, X::TypeCheck::Assignment,
    "the type of the caller's variable is checked";
is $typed, 2, 'and the variable keeps its value';

throws-like '$typed = "a"', X::TypeCheck::Assignment, 'the same through a module';
is $typed, 2, 'and the variable keeps its value there';
