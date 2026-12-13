use Test;

# `run(..., :out, :nl($sep))` makes the output pipe's `lines`/`get` split on
# `$sep`, and `:enc` decodes it (Shell::Capture's `capture(..., :nl, :enc)`).

plan 5;

my $p = run $*EXECUTABLE, '-e', 'print "one#two#three#"', :out, :nl('#');
is-deeply $p.out.lines.List, <one two three>, ':nl splits lines on the separator';

$p = run $*EXECUTABLE, '-e', 'print "one\0two\0thrée"', :out, :nl("\0"), :enc('UTF-8');
is-deeply $p.out.lines.List, <one two thrée>, 'a NUL separator, no separator at the end';

$p = run $*EXECUTABLE, '-e', 'print "\x00e1" ~ "ab\x0430"', :out, :nl('ab'), :enc('ISO-8859-1');
is-deeply $p.out.lines.List, <Ã¡ Ð°>, ':enc decodes the bytes';

$p = run $*EXECUTABLE, '-e', 'print "a#b#"', :out, :nl('#');
is $p.out.get, 'a', 'get reads one separated line';

$p = run $*EXECUTABLE, '-e', 'print "x\ny\n"', :out;
is-deeply $p.out.lines.List, <x y>, 'the default separator is still "\n"';
