use Test;

# ADR-22739: a method that builds objects from a list, as
# ML::TriesWithFrequencies' `make` does, runs as a specialized body: typed
# `my` reassigned, `@a[*-1]` and `@a[^(*-1)].reverse`, `key => v` named
# arguments mixed with out-of-band ones, `my %h = k => $v`, and a `push` of a
# Pair. Each call runs in sink position, past the tier's settling count.

plan 6;

role Trieish {
    has Str $.key;
    has Num $.value;
    has Trieish %.children;
    my Str $.rootLabel = 'ROOT';
}

class My::Trie does Trieish {
    method make(@chars, Num :$value = 1e0, Num :$bottomValue = 1e0,
                Bool :$verify-input = True --> My::Trie) {
        if $verify-input and not @chars.all ~~ Str {
            die "not strings";
        }
        if not so @chars {
            return Nil;
        }
        my My::Trie $res = My::Trie.new(key => @chars[*- 1], value => $bottomValue);
        for @chars[^(*- 1)].reverse -> $c {
            my %children = $res.key => $res;
            $res = My::Trie.new(key => $c, :$value, :%children);
        }
        my My::Trie $res2 = My::Trie.new(key => self.rootLabel, :$value);
        $res2.children.push: ($res.key => $res);
        $!key = $res2.key;
        return $res2;
    }
}

sub show($t) {
    $t.key ~ '(' ~ $t.children.keys.sort.map({ show($t.children{$_}) }).join(',') ~ ')'
}

my $t = My::Trie.new(key => 'x');
for ^400 -> $i {
    $t.make(<a b c>.map({ $_ ~ $i % 3 }).list, :!verify-input);
    $t.make(('q',), value => 2e0);
}
is show($t.make(<x y z>.list, :!verify-input)), 'ROOT(x(y(z())))', 'a chain of three';
is show($t.make(('w',).list)), 'ROOT(w())', 'one element: the loop runs no iteration';
is $t.make(<p q>.list, value => 3e0).children<p>.value, 3e0, 'the value reaches the inner nodes';
is $t.make(<p q>.list, bottomValue => 5e0).children<p>.children<q>.value, 5e0,
    'the bottom value reaches the leaf';
nok $t.make(().list).defined, 'an empty list returns Nil';
throws-like { $t.make((1, 2).list) }, X::AdHoc, message => 'not strings',
    'the check still dies on a non-string';
