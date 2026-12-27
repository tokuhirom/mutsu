use v6;
use Test;

# An adverb belongs to the loosest operator before it that is tighter than item
# assignment, not to the subscript it touches.

plan 63;

my %h;
my @a = 1, 2;

sub f(|) { }

sub error-of($code) {
    try EVAL $code;
    $! ?? $!.message !! 'no error'
}

# Operators that are no calls take no adverb.
for (
    'True && %h<a>:exists'      => '&&',
    'True || %h<a>:exists'      => '||',
    'True // %h<a>:exists'      => '//',
    'True ^^ %h<a>:exists'      => '^^',
    '1 xx @a[0]:exists'         => 'xx',
    '1 == %h<a>:exists'         => '==',
    '1 != @a[0]:exists'         => '!=',
    '1 ~~ @a[0]:exists'         => '~~',
    '5 (elem) %h<a>:exists'     => '(elem)',
    '1 && @a[0]:k'              => '&&',
    '1 && @a[0]:delete'         => '&&',
    '1 && !@a[0]:exists'        => '&&',
    '1 && 2 + @a[0]:exists'     => '&&',
    '1 == @a[0] :exists'        => '==',
    '1 [&&] @a[0]:exists'       => '&&',
    'f 1 == @a[0]:exists'       => '==',
    'so 1 !== @a[0]:exists'     => '==',
    '1 ?? 2 !! (1 == @a[0]:exists)' => '==',
    '* == @a[0]:exists'         => '==',
) {
    is error-of(.key), "You can't adverb &infix:<{.value}>", .key;
}
is error-of('1 < 2 < @a[0]:exists'), "You can't adverb \&infix:«<»", 'a chain of comparisons';
is error-of('my $x = 1 && @a[0]:exists'), "You can't adverb \&infix:<\&\&>", 'in an assignment';
is error-of('if 1 && %h<a>:exists { }'), "You can't adverb \&infix:<\&\&>", 'in a condition';
is error-of('my %i = a => 1 && @a[0]:exists'), "You can't adverb \&infix:<\&\&>", 'in the value of a pair';

# Operators that are routines are called with it.
for '1 + @a[0]:exists', '1 but @a[0]:exists', '1 (|) @a[0]:exists', '++@a[0]:exists', '"a" ~ @a[0]:exists', '1 min @a[0]:exists', '1 % @a[0]:exists',
    '1 cmp @a[0]:exists', '1 .. @a[0]:exists', '1 + 2 * @a[0]:exists',
    '-@a[0]:exists', '+@a[0]:exists', '~@a[0]:exists', '^@a[0]:exists' -> $code {
    like error-of($code), /'Cannot resolve caller ' ['infix' | 'prefix'] .* ':exists)'/, $code;
}
{
    sub infix:<foo>($a, $b, :$exists) { "$a $b {$exists.raku}" }
    is (1 foo @a[0]:exists), '1 1 Bool::True', 'an operator that takes the adverb gets it';
    is (1 foo @a[0]:!exists), '1 1 Bool::False', '... also a negated one';
    is (1 foo (@a[0]:exists)), '1 True Any', '... but not one in parentheses';
}

# A conditional takes none, and an adverb is too loose for its middle part.
like error-of('True ?? 1 !! %h<a>:exists'), /^ "You can't adverb"/, 'the last part of a conditional';
is error-of('True ?? %h<a>:exists !! 2'),
    'Precedence of :exists is too loose to use inside ?? !!; please parenthesize',
    'the middle part of a conditional';
is (True ?? (%h<a>:exists) !! 2), False, 'the middle part in parentheses';
is (False ?? 1 !! (%h<a>:exists)), False, 'the last part in parentheses';

# The subscript keeps it when no such operator stands before it.
is (%h<a>:exists && 1), False, 'the left operand of &&';
is (@a[0]:exists == 1), True, 'the left operand of ==';
is (True && (@a[0]:exists)), True, 'in parentheses';
is (1 + (@a[0]:exists)), 2, 'in parentheses behind +';
is-deeply (1, @a[0]:exists), (1, True), 'behind a comma';
is-deeply (1 => @a[0]:exists), (1 => True), 'the value of a pair';
is-deeply [1, @a[5]:exists], [1, False], 'in an array';
is (so @a[0]:exists), True, 'behind so';
is (not @a[0]:exists), False, 'behind not';
is (1 and @a[0]:exists), True, 'behind and';
is (0 or @a[0]:exists), True, 'behind or';
is (1 andthen @a[0]:exists), True, 'behind andthen';
is (1 xor @a[9]:exists), 1, 'behind xor';
my $x = @a[0]:exists;
is $x, True, 'behind =';
my $y;
$y ||= @a[0]:exists;
is $y, True, 'behind ||=';
$y = 5;
$y += @a[0]:exists;
is $y, 6, 'behind +=';
is-deeply (1 if @a[0]:exists), 1, 'behind a statement modifier';
is @a.grep({ @a[$_]:exists }).elems, 1, 'in a block';
is-deeply (1 && @a[0, 1]), (1, 2), 'no adverb at all';
