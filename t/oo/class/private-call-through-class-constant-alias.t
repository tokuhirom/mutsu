use lib 't/lib';
use Test;

# `$o!ALIAS::meth`, where ALIAS is a class-body `constant` naming the trusting
# class, resolves the alias from the class's statics once the body has ended,
# in a module and in the same file (Intl::CLDR, the regression of #21956).

use PrivateConstAlias;

plan 2;

is PrivateConstAlias.new(names => <a b>).sel.first-name, 'a',
    'a module class reaches the trusting class through its constant alias';

class Owner {
    has $.v = 'own';
    class Sel { ... }
    trusts Sel;
    method !v { $!v }
    class Sel {
        constant O = Owner;
        method get($o) { $o!O::v }
    }
}
is Owner::Sel.get(Owner.new), 'own', 'the same in one file';
