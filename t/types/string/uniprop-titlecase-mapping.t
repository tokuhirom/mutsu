use Test;

plan 7;

# A Greek letter with an iota subscript keeps the subscript in titlecase.
is-deeply 8130.chr.uniprop('Titlecase_Mapping').ords.List, (8138, 837), 'eta with varia and iota';
is-deeply 8085.chr.uniprop('Titlecase_Mapping').ords.List, (8093,), 'eta with dasia and oxia';
is-deeply 8115.chr.uniprop('Titlecase_Mapping').ords.List, (8124,), 'alpha with iota';
is-deeply 8085.chr.uniprop('Uppercase_Mapping').ords.List, (7981, 921), 'the uppercase has a whole iota';
is 'ß'.uniprop('Titlecase_Mapping'), 'Ss', 'sharp s';
is 'ﬀ'.uniprop('Titlecase_Mapping'), 'Ff', 'a ligature';
is 'ǆ'.uniprop('Titlecase_Mapping'), 'ǅ', 'a digraph with a titlecase form';
