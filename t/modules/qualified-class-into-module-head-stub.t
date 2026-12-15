use Test;
use lib $?FILE.IO.parent(2).add('lib');
use QualHead::Types;

plan 5;

# `class QualHead::Enum` in `unit module QualHead::Types` is a known type to the
# importer's parse: a `when` matcher does not gobble its block (GraphQL).
sub kind($x) {
    given $x {
        when QualHead::Enum { 'E' }
        when QualHead::Other { 'O' }
        default { 'D' }
    }
}

is kind(QualHead::Enum.new), 'E', 'when matches the imported qualified class';
is kind(QualHead::Other.new), 'O', 'second qualified class matches too';
is kind(42), 'D', 'other values fall through';
is QualHead::Enum.new.hi, 'enum', 'the class is reachable by its written name';
is QualHead::Enum.^name, 'QualHead::Types::QualHead::Enum', '.^name keeps the module prefix';
