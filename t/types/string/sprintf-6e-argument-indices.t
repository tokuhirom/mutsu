use v6.e.PREVIEW;
use Test;

# In 6.e a width or precision can name its argument too, an index leaves the
# implicit order alone, and the arguments left over are ignored.
plan 24;

sub refused(Str $format, *@args) {
    try sprintf($format, |@args);
    $!.^name.subst('X::Str::Sprintf::Directives::') ~ ': ' ~ $!.message.words.head(9).join(' ')
}

is sprintf('%2$*1$d', 6, 42), '    42', 'a width and a value by index';
is sprintf('%*2$d', 42, 6), '    42', 'a width by index';
is sprintf('%.*2$f', 1.5, 3), '1.500', 'a precision by index';
is sprintf('%*3$.*2$f', 1.25, 1, 8), '     1.2', 'both by index';
is sprintf('%2$d %d %d', 1, 2), '2 1 2', 'an index does not advance the order';
is sprintf('%1$s', 'a', 'b', 'c'), 'a', 'arguments left over';

is refused('%3$s %s', 'a', 'b'), 'Count: Your printf-style directives specify 3 arguments, but 2 arguments', 'the highest index is needed';
is refused('%2$s', 'a'), 'Count: Your printf-style directives specify 2 arguments, but 1 argument', 'an index alone';
is refused('%0$s', 'a'), 'Unsupported: Directive 0$ is not valid in sprintf format \'%0$s\'', 'index 0';
is refused('%1$%', 3), 'Unsupported: Directive % is not valid in sprintf format \'%1$%\'', 'a percent sign with an index';

my $format = Format.new('%2$x-%1$d');
is $format('10', 255), 'ff-10', 'Format called';
is $format(10, 255, 3), 'ff-10', '... with an argument left over';
is $format.arity, 2, '... .arity';
is $format.count, Inf, '... .count';
is-deeply $format.directives.List, <d x>, '... .directives go by argument';
is $format.Callable.count, Inf, '... .Callable takes any number';
is Format.new('%d %x').count, 2, '.count without an index';
is Format.new('%*d').directives, <* d>, '.directives of a star width';
is Format.new('%*2$d').directives, <d *>, '... that names its argument';
is Format.new('%2$x %x %b').directives, <x b>, 'two directives of one argument';

is $format.handle-iterator((1..4).iterator, ' | '), '2-1 | 4-3', '.handle-iterator';
is $format.handle-iterator((1, 2, 3, 4).iterator), "2-1\n4-3", '... joins with a newline';
is (1..4).fmt($format, '|'), '2-1|4-3', '.fmt with a Format';
is (a => 1).fmt('%2$s%1$s'), '1a', '.fmt of a Pair';
