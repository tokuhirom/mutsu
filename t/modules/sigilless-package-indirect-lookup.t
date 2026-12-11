use Test;

plan 5;

module WordSource {
    sub plus($context) is export { 1 }
    sub minus($context) is export { 2 }
    our sub marker { 'package member' }
}

sub exported-words(\wordmod, $tag) {
    my \exports = ::wordmod::($tag);
    exports::.keys.sort
}

sub short-stash-name(\e) { e::.keys.sort }

class WordList {
    has @.names;

    submethod BUILD(:@modules) {
        for @modules -> \wordmod {
            @!names.append(self.names-from(wordmod));
        }
    }

    method names-from(\wordmod) {
        my \exports = ::wordmod::('EXPORT::DEFAULT');
        exports::.keys.sort
    }
}

is-deeply exported-words(WordSource, 'EXPORT::DEFAULT').List,
    ('&minus', '&plus'), 'a dynamic segment follows the package held by a sigilless parameter';
ok short-stash-name(WordSource).grep('&marker'), 'a sigilless e can name the package stash';
is ::('WordSource::EXPORT::DEFAULT').WHO.keys.elems, 2,
    'an indirect lookup starting with a literal package still works';
is-approx e, 2.718281828, 'the builtin e remains available outside the parameter scope';
is-deeply WordList.new(modules => [WordSource]).names.List,
    ('&minus', '&plus'), 'an aliased array element retains its package when passed to a method';
