use v6.e.PREVIEW;
use lib 't/lib';
use Test;

# `1 && .<a>:exists` is refused, but only as part of the finished program: the
# action of a slang may use the two operands on their own. The adverb belongs to
# the application, not to the subscript.

plan 4;

use AdverbTakerSlang;

sub capture(&code) {
    my $out = '';
    {
        my $*OUT = class { method print(*@a) { $out ~= @a.join; True }; method flush { } }.new;
        code();
    }
    $out
}

given {a => 1} {
    is capture({ parts 5 && .<a>:exists; }), "5 1\n", 'the operands of an application with an adverb';
    is capture({ parts 5 && .<b>:exists; }), "5 (Any)\n", '... without the adverb, which is the application\'s';
}
is capture({ parts 5 && 6; }), "5 6\n", 'an application without one';
is capture({ whole 5 + 6; }), "11\n", 'an application taken whole';
