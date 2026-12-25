use v6;
use Test;

# The operand a sunk short-circuit operator yields is reported where it is
# written, also after a `take`.

plan 11;

sub worries(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close);
    $proc.err.slurp(:close)
}

like worries('gather { take 1, 2 and 3 }'),
    /'constant integer 3 in sink context' .* 'take 1, 2 and <HERE>3 }'/, 'after a take';
like worries('my $x = 3; gather { take 1 or $x }'),
    /'Useless use of $x in sink context' .* 'take 1 or <HERE>$x }'/, 'a variable';
like worries('my @a = gather { take 1 and 3 for 1 }'),
    /'take 1 and <HERE>3 for 1'/, 'before a modifier';
like worries('say 1, 2 and 3'), /'say 1, 2 and <HERE>3'/, 'after a call';
like worries('say(1) and 0x10'),
    /'constant integer 0x10 in sink context' .* 'and <HERE>0x10'/, 'spelled as written';
like worries('say 1 and "a"'), /'and "<HERE>a"'/, 'into a string';
my $two = worries('say 1, 2 and 3, 4');
like $two, /'and <HERE>3, 4'/, 'the first of a list';
like $two, /'and 3, <HERE>4'/, 'and the second';
unlike worries('say 1 and 3 for 1'), /'use Nil instead'/, 'no hint at Nil';
like worries('say 1 and 3; 4 while 0'), /'and <HERE>3;'/, 'the statement around it is the right one';
is worries('gather { take 1 and say 3 }'), '', 'a call is no useless value';
