use Test;

# `&name` read again and again in the scope that declares `sub name`.

plan 30;

sub plus1($v) { $v + 1 }
sub twice($v) { plus1(plus1($v)) }
my $offset = 10;
sub shifted($v) { $v + $offset }
sub counter() { state $n = 0; ++$n }

sub apply(&f, |c) { f(|c) }

{
    my $x = 0;
    cas $x, &plus1 for ^20;
    is $x, 20, 'cas with a sub read each time';
    is (1..5).map({ apply(&plus1, $_) }), '2 3 4 5 6', 'passed from a block';
    my @l;
    for ^5 { @l.push: apply(&twice, $_) }
    is @l, '2 3 4 5 6', 'a sub that calls another';
}

my @seen;
for ^4 { $offset = $_; @seen.push: apply(&shifted, 1) }
is @seen, '1 2 3 4', 'a sub that reads a variable of the file';

my @ids;
@ids.push(&plus1.WHICH) for ^4;
is @ids.unique.elems, 1, 'one identity';
ok &plus1 === &plus1, 'and === says so';
is (apply(&counter) xx 4), '1 2 3 4', 'one state variable';

# A sub of an inner block hides the outer one for as long as the block runs.
for ^3 -> $i {
    my @r;
    @r.push: apply(&plus1, 1);
    {
        sub plus1($v) { $v * 100 }
        @r.push: apply(&plus1, 1) for ^2;
    }
    @r.push: apply(&plus1, 1);
    is @r, '2 100 100 2', "an inner sub of the same name, round $i";
}

# A sub in a loop body closes over that iteration.
my @kept;
for ^3 -> $i {
    sub local() { $i }
    @kept.push: &local for ^2;
}
is @kept.map({ .() }), '0 0 1 1 2 2', 'each iteration has its own';

# A value taken earlier, and a role mixed into a copy.
my &old = &plus1;
my $mixed = &plus1 but role { method tag() { 'T' } };
is $mixed.tag, 'T', 'a role mixed into a copy';
nok &plus1.can('tag'), 'does not reach the sub';
is apply(&plus1, 1), 2, 'which still runs';

# .wrap and .unwrap between reads.
sub wrapped($v) { $v }
is apply(&wrapped, 5), 5, 'before the wrap';
is apply(&wrapped, 5), 5, 'and again';
my $handle = &wrapped.wrap(-> $v { callwith($v) + 1000 });
is apply(&wrapped, 5), 1005, 'wrapped, through a new read';
is wrapped(5), 1005, 'and by name';
&wrapped.unwrap($handle);
is apply(&wrapped, 5), 5, 'unwrapped';
is apply(&old, 1), 2, 'a kept copy of another sub';

# A role mixed in place.
sub marked($v) { $v }
apply(&marked, 1) for ^3;
&marked does role { method mark() { 'M' } };
is &marked.mark, 'M', 'does in place shows in a later read';
is apply(&marked, 7), 7, 'and it still runs';

# EVAL sees and declares its own.
is EVAL('sub plus1($v) { $v - 1 }; my @r; @r.push(apply(&plus1, 1)) for ^2; @r'), '0 0', 'the sub of an EVAL';
is apply(&plus1, 1), 2, 'and the outer one after it';

# In a class body and in a routine of the same name's scope.
class C {
    sub helper($v) { $v ~ 'C' }
    method run() { (^3).map({ apply(&helper, $_) }).join(' ') }
}
sub helper($v) { $v ~ 'F' }
is C.run, '0C 1C 2C', 'the sub of a class';
is (^3).map({ apply(&helper, $_) }).join(' '), '0F 1F 2F', 'the sub of the file';
is C.run, '0C 1C 2C', 'and the class again';

# A multi and a recursive sub.
multi pick(Int $) { 'int' }
multi pick(Str $) { 'str' }
is (1, 'a', 2).map({ apply(&pick, $_) }), 'int str int', 'a multi';
sub fact($n) { $n < 2 ?? 1 !! $n * &fact($n - 1) }
is (^5).map({ apply(&fact, $_) }), '1 1 2 6 24', 'a recursive sub that names itself';
is &plus1.name, 'plus1', 'the name';
