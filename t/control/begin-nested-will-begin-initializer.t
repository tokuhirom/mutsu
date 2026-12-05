use Test;

plan 4;

my $s = '';
{
    my $b will begin { $s ~= 'b' };
    BEGIN $s ~= 'c';
}
is $s, '', 'unit initializer resets nested will begin and BEGIN effects';

my @log;
{
    BEGIN @log.push('a');
    my $v will begin { @log.push('b') };
    BEGIN @log.push('c');
}
is @log.join, 'abc', 'nested will begin keeps source order with BEGIN';

my $outer = '';
{
    my $inner will begin { $_ = 7; $outer ~= 'b' };
    BEGIN $outer ~= 'c';
    is $inner, 7, 'nested will begin receives the declared container';
}
is $outer, '', 'unit initializer still follows container mutation';
