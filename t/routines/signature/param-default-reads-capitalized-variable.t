use Test;

plan 44;

# Defaults and `where` clauses that read a variable of the program's own file
# whose name starts with a capital. First an omitted named parameter's
# arithmetic default: every shape is called often enough to be compiled.

my $M = 3;
our $O = 4;
my Int $typed = 5;
my $late;

sub with-my($x, :$t = 2 * $M)          { $x + $t }
sub with-our($x, :$t = 2 * $O)         { $x + $t }
sub with-both($x, :$t = $M * $O - 1)   { $x + $t }
sub with-typed($x, :$t = -$typed)      { $x + $t }
sub with-late($x, :$t = $late + 1)     { $x + $t }

sub sum-of(&c, $n = 300) { my $s = 0; my $i = 0; while $i < $n { $s += c($i); $i++ }; $s }

is sum-of({ with-my(1) }), 2100, 'a `my` of the file';
is sum-of({ with-our(1) }), 2700, 'an `our` of the file';
is sum-of({ with-both(1) }), 3600, 'both';
is sum-of({ with-typed(1) }), -1200, 'a typed one, negated';
is sum-of({ with-my(1, t => 2) }), 900, 'the argument is passed';

# A change is seen by the next call.
{
    my $s = 0;
    for ^300 { $M = $_; $s += with-my(0) }
    is $s, 89700, 'an assignment between the calls';
    $M = 3;
    $s = 0;
    for ^300 { $O = $_; $s += with-our(0) }
    is $s, 89700, 'the same with `our`';
    $O = 4;
}

# The caller's variables are not the routine's.
sub shadowing-caller($n) {
    my $M = 1000; my $O = 1000;
    my $s = 0; my $i = 0;
    while $i < $n { $s += with-my(0) + with-our(0); $i++ }
    $s + 0 * ($M + $O)
}
is shadowing-caller(300), 4200, 'a calling sub with variables of these names';
sub shadowing-params($M, $O) { with-my($M) + with-our($O) }
is sum-of({ shadowing-params(100, 200) }), 94200, 'a calling sub with such parameters';
{
    my $M = 1000; my $O = 1000;
    my $s = 0; my $i = 0;
    while $i < 300 { $s += with-my(0) + with-our(0); $i++ }
    is $s, 4200, 'a calling block with variables of these names';
    is $M + $O, 2000, '... which it still reads itself';
}
for 1000 -> $M {
    is sum-of({ with-my($M - 1000) }), 1800, 'a calling block with such a parameter';
}
my &closure = -> $M, $O { with-my(0) + with-our(0) };
is sum-of({ closure(50, 60) }), 4200, 'a calling closure';
is sum-of({ my $M = 9; with-my(0) }), 1800, 'a block passed as an argument';
class Caller { has $.M = 70; method go { my $M = 70; with-my(0) } }
my $c = Caller.new;
is sum-of({ $c.go }), 1800, 'a calling method';

# Recursion: each activation of the caller has its own.
sub down($M) { $M == 0 ?? 0 !! with-my(0) + down($M - 1) }
is down(300), 1800, 'recursive callers';

# A value that is no number leaves the default to the ordinary run.
$late = 1;
is sum-of({ with-late(0) }), 600, 'a number assigned later';
$late = '41';
is with-late(0), 42, 'a string';
$late = 1.5;
is with-late(0), 2.5, 'a Rat';
$late = (1, 2, 3);
is with-late(0), 4, 'a list counts its elements';
$late = 1;
is sum-of({ with-late(0) }), 600, 'and a number again';

# Bound again, the name means the other variable.
my $other = 20;
$M := $other;
is sum-of({ with-my(0) }), 12000, 'the variable is bound to another one';
$other = 30;
is with-my(0), 60, '... and follows it';

# In a thread.
is (await start { sum-of({ with-my(0) }) }), 18000, 'called on another thread';
is (^4).map({ start { sum-of({ with-our(0) }) } }).map({ await $_ }).sum, 9600, 'and on four';

# The variable's name in an EVAL.
is EVAL('my $M = 5; with-my(0) + 0 * $M'), 60, 'called from an EVAL with its own';

# The other expressions a declaration runs later, each read from a block that
# has its own variable of the name.
my $LIMIT = 4;
my $limit = 4;
sub scalar-default(:$t = $LIMIT)           { $t }
sub positional-default($t = $LIMIT)        { $t }
sub block-default(:$t = do { 2 * $LIMIT }) { $t }
sub where-clause($x where { $_ < $LIMIT }) { 'ok' }
class Limited {
    has $.plain = $LIMIT;
    has $.lower = $limit;
    has $.block = do { $LIMIT };
    method default(:$t = $LIMIT) { $t }
    method constraint($x where { $_ < $LIMIT }) { 'ok' }
}
role Limiting { has $.r = $LIMIT; method in-role(:$t = $LIMIT) { $t } }
class DoesLimiting does Limiting { }
sub outcome(&c) { (try c()) // 'dies' }
{
    my $LIMIT = 10; my $limit = 10;
    is scalar-default(), 4, 'a default that is the variable';
    is positional-default(), 4, 'of a positional parameter';
    is block-default(), 8, 'in a block';
    is outcome({ where-clause(7) }), 'dies', 'a `where` clause of a sub';
    is outcome({ where-clause(3) }), 'ok', '... which accepts what it should';
    my $o = Limited.new;
    is $o.plain, 4, 'an attribute default';
    is $o.lower, 4, '... with a lowercase name';
    is $o.block, 4, '... in a block';
    is $o.default, 4, 'a method parameter';
    is outcome({ $o.constraint(7) }), 'dies', 'a `where` clause of a method';
    is DoesLimiting.new.r, 4, 'an attribute default of a role';
    is DoesLimiting.new.in-role, 4, 'a method parameter of a role';
    is $LIMIT + $limit, 20, 'the block reads its own';
}
$LIMIT = 6;
is Limited.new.plain, 6, 'an assignment is seen by the attribute default';
is scalar-default(), 6, '... and by the parameter';

# An EVAL that declares the name does not change what the default reads.
EVAL 'my $LIMIT = 3; sub inner(:$t = $LIMIT) { $t }; inner()';
is scalar-default(), 6, 'after an EVAL with its own';

# In a routine, per activation.
sub maker($N) { my $K = $N; sub inner(:$t = 2 * $K) { $t }; &inner }
my @made = maker(1), maker(2);
is @made.map({ $_() }).join(' '), '2 4', 'a nested sub keeps the variable of its activation';
class Type { }
sub type-default(:$t = Type) { $t }
{ my class Type { method which { 'inner' } }; is type-default().^name, 'Type', 'a type name' }
