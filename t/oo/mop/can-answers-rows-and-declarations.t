use Test;

# `.^can` answers from the method table's rows and the class's own
# declarations (methods, and a grammar's tokens, rules and regexes), never
# from ClassHOW's meta-methods (ADR-21132 D6 condition 3).

plan 17;

grammar G {
    proto rule command {*}
    rule command:sym<a> { a }
    token t { x }
    regex r { y }
}
class K { method m {} }

ok  G.^can('command'),     'a grammar proto rule';
ok  G.^can('t'),           'a grammar token';
ok  G.^can('r'),           'a grammar regex';
ok  G.^can('parse'),       'Grammar.parse';
ok  K.^can('m'),           'a declared method';
ok  K.^can('new'),         'Mu.new';
nok K.^can('add_method'),  'ClassHOW.add_method is no method of the class';
nok K.^can('compose'),     'ClassHOW.compose is no method of the class';
nok K.^can('mro'),         'ClassHOW.mro is no method of the class';
ok  Int.^can('abs'),       'Int.abs';
nok Int.^can('name'),      'Int has no name method';
nok Int.^can('add_method'), 'nor ClassHOW.add_method';
nok Int.^can('find_method'), 'nor ClassHOW.find_method';
ok  Int.^can('CREATE'),    'Mu.CREATE';
ok  Str.^can('chars'),     'Str.chars';
nok K.new.^can('add_method'), 'an instance has no ClassHOW methods';
ok  K.new.^can('m'),       'an instance finds its declared method';
