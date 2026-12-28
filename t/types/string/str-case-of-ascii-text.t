# The case methods over ASCII text, and over text with one other character.
use Test;

my @all = (^128).map(*.chr);
is @all.map(*.uc).join, @all.map({ 'a' le $_ le 'z' ?? chr(.ord - 32) !! $_ }).join, 'uc of every ASCII character';
is @all.map(*.lc).join, @all.map({ 'A' le $_ le 'Z' ?? chr(.ord + 32) !! $_ }).join, 'lc';
is @all.map(*.fc).join, @all.map(*.lc).join, 'fc';
is @all.map(*.tc).join, @all.map(*.uc).join, 'tc';
is @all.map(*.tclc).join, @all.map(*.uc).join, 'tclc';

is 'hello WORLD'.tc, 'Hello WORLD', 'tc changes the first character';
is 'hELLO WORLD'.tclc, 'Hello world', 'tclc the others too';
is 'hELLO wORLD it'.wordcase, 'Hello World It', 'wordcase';
is ' ab'.tc, ' ab', 'a space first';
is '1ab'.tclc, '1ab', 'a digit first';
is ''.uc ~ ''.lc ~ ''.tc ~ ''.tclc ~ ''.fc, '', 'nothing';
is "a\r\nb".uc, "A\r\nB", 'a line end';
is "a\0b".uc, "A\0B", 'a null';

is 'straße'.uc, 'STRASSE', 'a letter that becomes two';
is 'éa'.uc, 'ÉA', 'an accent';
is "e\x[301]a".uc, 'ÉA', 'and a combining one';
is 'ΑΣ'.lc, 'ας', 'a final sigma';
is 'ßA'.fc, 'ssa', 'fc of a letter that becomes two';
is 'ǆa'.tc, 'ǅa', 'a letter with a title case';
is 'élan VITAL'.tclc, 'Élan vital', 'tclc';

is <a b>.map({ .uc }).join, 'AB', 'as a block';
is uc('ab') ~ lc('AB') ~ tc('ab') ~ fc('AB') ~ tclc('aB'), 'ABabAbabAb', 'as subs';
is <7a>.uc, '7A', 'an allomorph';
is (12).uc, '12', 'a number';
done-testing;
