# `our $n` of a package inside a module file is the variable its subs mean,
# also when the file has an `our` variable of the name.
use Test;
use lib $?FILE.IO.parent(2).add('lib-file-scalars').absolute;
use NestedOurs;

plan 27;

is NestedOurs::In::shown(), '20 20 21 20', 'a sub reads its package';
is NestedOurs::In::step(), '21 21 21 21', 'and steps it';
is NestedOurs::shown(), '1 1 1 1', 'the file keeps its own';
is NestedOurs::In::put(), '50 50 51 50', 'whole assignments';
is NestedOurs::In::add(), '52 50 51 7 52', 'compound assignments and .push';
is NestedOurs::In::block(), '52b12', 'from blocks';
is NestedOurs::In::inner(), '8 50 9 7 52', 'from an inner sub';
is NestedOurs::In::default(), 8, 'in the default of a parameter';
is NestedOurs::In::Deep::shown(), '300 50 9 7', 'two levels down';
is NestedOurs::In::Deep::step(), '301 50 9 7', 'a step two levels down';
is NestedOurs::In::shown(), '8 50 9 7 52', 'the level above keeps its own';
is NestedOurs::Cls::step(), 4001, 'a sub of a class';
is NestedOurs::Cls.m, 4002, 'a method of a class';
is NestedOurs::shown(), '1 1 1 1', 'the file still keeps its own';
is NestedOurs::step(), '2 2 1 2', 'and steps it';
is $NestedOurs::n, 2, 'by its full name: the file';
is $NestedOurs::In::n, 8, 'by its full name: the package';
is $NestedOurs::In::Deep::n, 301, 'by its full name: two levels down';
is $NestedOurs::Cls::n, 4002, 'by its full name: the class';

{
    my $n = 'mine';
    my &step = &NestedOurs::In::step;
    my @got = (^400).map({ step() });
    is @got[0], '9 51 9 7 53', 'through a code object';
    is @got[399], '408 450 9 7 452', 'the 400th call';
    my $last;
    $last = NestedOurs::In::step() for ^400;
    is $last, '808 850 9 7 852', 'the 800th call';
    is $n, 'mine', 'the variable of the program is untouched';
}
is NestedOurs::shown(), '2 2 1 2', 'nor is the one of the file';
is (await start { NestedOurs::In::step() }), '809 851 9 7 853', 'from a thread';
is (await start { NestedOurs::step() }), '3 3 1 3', 'the sub of the file from a thread';
is $NestedOurs::In::n, 809, 'the package at the end';
