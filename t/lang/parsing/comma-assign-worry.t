use v6;
use Test;

# `$x ,= …`, `@a ,= …` and their `xx=` forms store a list that holds its own
# container. Rakudo warns about them while it compiles.

plan 25;

sub worries(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :err;
    $proc.err.slurp(:close)
}
sub worry(Str $code, Str $operator, Str $container, Str $pointer) {
    my $err = worries($code);
    ok $err.contains("Using $operator on a $container is probably NOT what you want, as it will create"), "$code warns"
        or diag $err;
    ok $err.contains($pointer), '... and points at the left operand' or diag $err;
}

worry 'my @a; @a ,= 3; 1',         ',',  'array',  'my @a; <HERE>@a ,= 3';
worry 'my $x; $x ,= 3; 1',         ',',  'scalar', 'my $x; <HERE>$x ,= 3';
worry 'my $x = 3; $x xx= 2; 1',    'xx', 'scalar', 'my $x = 3; <HERE>$x xx= 2';
worry 'my @b; my @a; @b = (@a ,= 3); 1', ',', 'array', '(<HERE>@a ,= 3)';
worry 'my @a ,= 3; 1',             ',',  'array',  '<HERE>my @a ,= 3';
worry 'my $x; my $z = $x ,= 3; 1', ',',  'scalar', 'my $z = <HERE>$x ,= 3';
worry 'my $x; sub f(|) { }; f($x ,= 3); 1', ',', 'scalar', 'f(<HERE>$x ,= 3)';
worry 'my $x; sub f(|) { }; f $x ,= 3; 1',  ',', 'scalar', 'f <HERE>$x ,= 3';

for 'my %h; %h ,= (a => 1); 1',
    'my @a; @a[0] ,= 3; 1',
    'my %h; %h<a> ,= 3; 1',
    'my \z = my $; z ,= 3; 1',
    'my $x; $x [,]= 3; 1',
    'my $x; no worries; $x ,= 3; 1' {
    nok worries($_).contains('self-referential'), "$_ does not warn";
}

throws-like 'my $x; { use fatal; $x ,= 3 }', Exception,
    message => /'Using , on a scalar is probably NOT'/, 'an error under use fatal';
my $x = 1;
is ($x += 2), 3, 'another assignment operator is not affected';

ok worries('my $a-variable-with-a-long-name; my $another-variable-with-a-long-name; my $x; $x ,= 3; 1')
    .contains('------> other-variable-with-a-long-name; my $x; <HERE>'),
    'the line is cut to forty characters before the place';
