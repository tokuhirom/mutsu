use lib 't/lib';
use Test;

# A slang `routine-declarator`'s action works on the meta-object of the
# routine it declares at parse time (ADR-19903). That object answers the name
# it is declared with and, for a `proto`, that it is a dispatcher; and the
# proto the class installs is the object the action mixed a role into, as a
# plain method is (#19949, EEL's `proto pattern`). The class composes when
# the parser closes it (ADR-19959). Checked against rakudo (RakuAST frontend).

use ParseTimeProtoDeclaratorSlang;

plan 8;

class Family {
    proto tagged item {*}
    tagged item:sym<a> { 'a' }
    tagged plain { 'p' }
}

my $seen;
BEGIN $seen = @ParseTimeProtoDeclaratorSlang::seen.join(', ');
is $seen, 'item (dispatcher), item:sym<a>, plain',
    'the action reads each name, and a proto is a dispatcher';

my $item = Family.^find_method('item');
ok $item.can('tag'), 'the installed proto is the object the action mixed into';
is $item.tag, 'item', 'with the attribute the action wrote';
ok $item.is_dispatcher, 'and it is the dispatcher';
is Family.^find_method('item:sym<a>').tag, 'item:sym<a>', 'a :sym candidate keeps its own';
is Family.^find_method('plain').tag, 'plain', 'so does a plain method';
is Family.plain, 'p', 'the method runs';
is Family.^find_method('item:sym<a>').name, 'item:sym<a>', 'and keeps its name';
