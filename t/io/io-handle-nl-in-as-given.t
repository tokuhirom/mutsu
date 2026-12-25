use Test;

# `.nl-in` answers the value it was given (#23513).

plan 8;

my $path = $*TMPDIR.add("mutsu-nl-in-$*PID.txt");
$path.spurt: "a♥b♥♥c";
LEAVE $path.unlink;

{
    my $handle = $path.open(nl-in => ['♥']);
    is-deeply $handle.nl-in, ['♥'], 'an array of one';
    is-deeply $handle.lines.List, ('a', 'b', '', 'c'), 'which separates the lines';
    $handle.close;
}
{
    my $handle = open $path, nl-in => ['♥', '♥♥'];
    is-deeply $handle.nl-in, ['♥', '♥♥'], 'the order is kept';
    is $handle.get, 'a', 'the first line';
    is $handle.get, 'b', 'the second';
    $handle.nl-in = ['x'];
    is-deeply $handle.nl-in, ['x'], 'assigned';
    $handle.nl-in = 'y';
    is-deeply $handle.nl-in, 'y', 'a string stays one';
    $handle.close;
}
is-deeply IO::Handle.new(:$path, nl-in => ['z']).open.nl-in, ['z'], 'from .new';
