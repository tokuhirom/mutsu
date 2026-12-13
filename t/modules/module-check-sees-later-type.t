use Test;
use lib $?FILE.IO.parent(2).add('lib');
use CheckSeesLaterType;

# A module's CHECK phaser runs at the end of the module's compilation, so it
# sees every type the module declares, those after it included (#21909, the
# shape of Intl::BCP47's `(CHECK ::('UnicodeLocaleExtension')).new`).
# Expected values are rakudo 2026.11's.

plan 3;

is Early.later(1).hi, 'later', "a method's value-form CHECK finds a later class";
is Early.later-sub(1).^name, 'LaterRole', "one in a method with a lexical finds a later role";
is top-check-saw(), 'Later', 'a top-level CHECK finds a later class';
