use Test;

# Where the worry "Redeclaration of symbol" points: behind the shape and the
# traits of the second declaration, on the line it ends. `my $x .= new` declares
# a variable like any other declaration.

plan 15;

sub worry(Str $code) {
    my $file = $*TMPDIR.add("redeclaration-worry-{$*PID}-{$++}.raku");
    LEAVE $file.unlink;
    $file.spurt($code);
    my $proc = run $*EXECUTABLE, $file, :out, :err;
    $proc.out.slurp(:close);
    $proc.err.slurp(:close).lines.grep(/ 'raku:' \d | '------>' /).map({
        .subst(/ .* 'raku:' /, 'line ').subst(/ .* '------> ' /, '')
    }).join(' | ');
}

for (
    'my $x = 1; my $x where 1 = 1'          => 'line 1 | my $x = 1; my $x where 1<HERE> = 1',
    'my $x = 1; my Int $x where * > 3 = 7'  => 'line 1 | my $x = 1; my Int $x where * > 3<HERE> = 7',
    'my $x = 1; my $x is default(3) = 7'    => 'line 1 | my $x = 1; my $x is default(3)<HERE> = 7',
    'my $x = 1; my $x is default(3);'       => 'line 1 | my $x = 1; my $x is default(3)<HERE>;',
    'my @x; my @x of Int = 1, 2'            => 'line 1 | my @x; my @x of Int<HERE> = 1, 2',
    'my @x; my @x[3];'                      => 'line 1 | my @x; my @x[3]<HERE>;',
    'my %h; my %h{Int};'                    => 'line 1 | my %h; my %h{Int}<HERE>;',
    'my $x = 1; my $x = 7'                  => 'line 1 | my $x = 1; my $x<HERE> = 7',
    "my \$x = 1; my \$x\n  where 1 = 1"     => 'line 2 |   where 1<HERE> = 1',
    "my\n \$x = 1; my\n \$x = 2"            => 'line 3 |  $x<HERE> = 2',
    'my $x = 1; my Int $x .= new'           => 'line 1 | my $x = 1; my Int $x<HERE> .= new',
    'my Int $x .= new; my $x = 1'           => 'line 1 | my Int $x .= new; my $x<HERE> = 1',
    'my Int $x .= new; { my Int $x .= new }' => '',
    'my $x = 1; { my $x is default(3) }'    => '',
    'my $x = 1; my $y = $(my $x = 2; 3)'    => 'line 1 | my $x = 1; my $y = $(my $x<HERE> = 2; 3)',
) {
    is worry(.key), .value, .key.lines.join(' ');
}
