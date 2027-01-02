# An EXPORT hook finds the tagged exports of its file through `UNIT::<EXPORT>`,
# the word `EXPORT` and `UNIT::EXPORT::DEFAULT::` (Selkie, #26116).
use lib 't/lib';
use Test;
use UnitExportStash;

plan 4;

is some('1'), 'V1', 'UNIT::<EXPORT>';
is renamed(), 'other', 'the word EXPORT inside sub EXPORT';
is direct('2'), 'V2', '&UNIT::EXPORT::DEFAULT::some';
is UNIT::<EXPORT>.^name, 'EXPORT', "a program's UNIT has one too";
