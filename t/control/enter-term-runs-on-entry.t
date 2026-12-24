use Test;

plan 26;

# an ENTER written as a term runs when its scope is entered
{
    my @log;
    {
        @log.push: 'first';
        my $x = ENTER { @log.push: 'enter'; 3 };
        @log.push: $x;
    }
    is-deeply @log, ['enter', 'first', 3], 'in a block';
}
{
    my @log;
    sub f($n) { @log.push: 'first'; return ENTER { @log.push: 'enter'; $n * 2 } }
    is f(4), 8, 'the value in a sub';
    is-deeply @log, ['enter', 'first'], 'the order in a sub';
}
{
    my @log;
    my class A { method m($n) { @log.push: 'first'; my $x = ENTER { @log.push: 'enter'; $n }; $x } }
    is A.new.m(4), 4, 'the value in a method';
    is-deeply @log, ['enter', 'first'], 'the order in a method';
}
{
    my @log;
    {
        ENTER @log.push: 'a';
        my $x = ENTER { @log.push: 'b'; 1 };
        ENTER @log.push: 'c';
    }
    is-deeply @log, ['a', 'b', 'c'], 'in source order with ENTER statements';
}
{
    my @log;
    for 1..2 { @log.push: "body $_"; @log.push: ENTER { @log.push: "enter $_"; "value $_" } }
    is-deeply @log, ['enter 1', 'body 1', 'value 1', 'enter 2', 'body 2', 'value 2'], 'in a loop';
}
{
    my @log;
    { LEAVE @log.push: ENTER { @log.push: 'enter'; 'value' }; @log.push: 'body' }
    is-deeply @log, ['enter', 'body', 'value'], 'in a blockless LEAVE';
}
{
    my @log;
    { LEAVE { @log.push: ENTER { @log.push: 'enter'; 'value' } }; @log.push: 'body' }
    is-deeply @log, ['body', 'enter', 'value'], 'in the block of a LEAVE';
}
{
    my @log;
    { @log.push: 'body'; @log.push(ENTER { @log.push: 'enter'; 'value' }) if 0 }
    is-deeply @log, ['enter', 'body'], 'under a statement modifier';
}
{
    my @log;
    if 0 { @log.push: ENTER { @log.push: 'enter'; 1 } }
    is-deeply @log, [], 'not for a block that is not entered';
}
{
    my @a = ENTER { 1, 2 };
    is-deeply @a, [1, 2], 'a list value';
    my $x = 5;
    { my $y = ENTER { $x }; $x = 6; is $y, 5, 'the value it had on entry' }
    is (ENTER 5) + 1, 6, 'in an operand';
}
sub countdown($n) { my $x = ENTER { my $m = $n; $m * 2 }; countdown($n - 1) if $n; $x }
is countdown(3), 6, 'a recursive call has its own';
is EVAL('my @l; @l.push: 1; @l.push: ENTER { 2 }; @l.join(",")'), '1,2', 'in an EVAL';

# the term stands for the container the phaser returned
{
    my $x := ENTER { my $q = 5; $q };
    $x = 9;
    is $x, 9, 'a declaration bound to the term is writable';
    my $s;
    $s := ENTER { my $q = 5; $q };
    $s = 9;
    is $s, 9, 'so is a variable bound to it';
    my $y = 5;
    { my $z := ENTER { $y }; $z = 9 }
    is $y, 9, 'a bound term writes to the variable the phaser named';
    { $y = 7; my $z = ENTER { $y }; is $z, 7, 'and reads it where it stands' }
    my $five := ENTER 5;
    throws-like { $five = 6 }, Exception, 'a term with a plain value stays immutable';
}

# a variable of the program that its ENTER phaser assigns keeps the value
for 'my $x; ENTER { $x = 3 }; print $x',
    'my Int $x; ENTER { $x = 3 }; print $x',
    'my @x; ENTER { @x = 3 }; print @x' -> $code {
    my $run = run $*EXECUTABLE, '-e', $code, :out;
    is $run.out.slurp(:close), '3', $code;
}
{
    my $run = run $*EXECUTABLE, '-e', 'print 1; my $x = ENTER { print 2; 3 }; print $x', :out;
    is $run.out.slurp(:close), '213', 'the mainline';
    my $exits = run $*EXECUTABLE, '-e', 'my $x = ENTER { exit; 3 }; END { print "end" }', :out;
    is $exits.out.slurp(:close), '', 'an exit on entry to the mainline runs no END';
}
