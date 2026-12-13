use v6;
use Test;

# `handles` takes an interpolating word list too: `«...»` / `<<...>>`. Its
# words are delegated methods, and a colon pair in it renames one
# (`:exposed<target>`). Vikna's `Vikna::Widget` writes
# `has Vikna::WAttr:D $.attr is required handles«fg bg style :bg-pattern<pattern>»`.

plan 6;

class Attr {
    has $.fg = 'red';
    has $.bg = 'blue';
    has $.pattern = 'dots';
}

class W {
    has Attr:D $.attr is required handles«fg bg :bg-pattern<pattern>»;
}

my $w = W.new(attr => Attr.new);
is $w.fg, 'red', 'a word of «» is delegated';
is $w.bg, 'blue', 'every word of «» is delegated';
is $w.bg-pattern, 'dots', 'a colon pair in «» renames';
nok W.can('pattern'), 'the rename target is not exposed under its own name';

class W2 {
    has $.attr handles<<fg bg>>;
}
my $w2 = W2.new(attr => Attr.new);
is $w2.fg, 'red', 'a word of <<>> is delegated';
is $w2.bg, 'blue', 'every word of <<>> is delegated';
