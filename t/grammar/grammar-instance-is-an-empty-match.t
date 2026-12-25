use v6;
use Test;

# `Grammar` is a subclass of `Match` (#23190): what `Grammar.new` answers is a
# Match that has matched nothing, and the `self` of a method called as a rule
# is the match so far.

plan 35;

grammar G { token TOP { a } }

{
    my $g = G.new;
    is $g.gist, "\x[FF62]\x[FF63]", 'a fresh grammar object gists as an empty match';
    is $g.Str, '', '.Str is empty';
    is $g.chars, 0, '.chars is 0';
    is $g.list.elems, 0, '.list is empty';
    is $g.hash.elems, 0, '.hash is empty';
    ok $g ~~ Match, 'it is a Match';
    is $g.^name, 'G', 'its type is the grammar';
    is $g.parse('a').Str, 'a', 'it still parses';
    is $g.gist, "\x[FF62]\x[FF63]", 'and parsing leaves it empty';
}

{
    my grammar Bless { method new { self.bless } }
    for ^2 {
        is Bless.new.gist, "\x[FF62]\x[FF63]", "self.bless, call $_";
        is Bless.bless.gist, "\x[FF62]\x[FF63]", "bless from outside, call $_";
    }
    my grammar Next { has $.a; method new(:$a) { nextwith(a => $a + 1) } }
    my $n = Next.new(a => 1);
    is $n.a, 2, 'nextwith reaches the constructor';
    is $n.gist, "\x[FF62]\x[FF63]", 'and answers an empty match';
}

{
    my grammar Own { has $.str = 'x'; has $.n; token TOP { a } }
    my $o = Own.new(n => 4);
    is $o.str, 'x', "an attribute called str is the grammar's own";
    is $o.n, 4, 'a named argument is stored';
    is $o.gist, "\x[FF62]\x[FF63]", 'neither shows in the gist';
    is $o.Str, '', 'nor in the Str';
}

{
    my @seen;
    my grammar Rule {
        token e { <?> }
        method x {
            @seen = self.Str, self.gist, self.raku, self.chars, "{self}", self.from, self.pos,
                self.list.elems;
            self.e
        }
        token TOP { a <x> b }
    }
    is Rule.parse('ab').Str, 'ab', 'a method called as a rule';
    is @seen[0], 'a', 'its self has the text so far as .Str';
    is @seen[1], "\x[FF62]a\x[FF63]", '.gist';
    is @seen[2], 'Match.new(:orig("ab"), :from(0), :pos(1))', '.raku';
    is @seen[3], 1, '.chars';
    is @seen[4], 'a', 'interpolated';
    is-deeply @seen[5, 6], (0, 1), '.from and .pos';
    is @seen[7], 0, '.list has no captures';
}

{
    # `Match`'s own named arguments build the match.
    my $g = G.new(:orig("abc"), :from(1), :pos(2), :made(3));
    is $g.gist, "\x[FF62]b\x[FF63]", 'G.new(:orig, :from, :pos)';
    is $g.raku, 'Match.new(:orig("abc"), :from(1), :pos(2), :made(3))', '.raku';
    is $g.postmatch, 'c', '.postmatch';
    is $g.made, 3, '.made';
    nok G.new(:orig("abc"), :pos(-1)).Bool, 'a negative :pos is a failed match';
    my class M is Match { has $.z }
    my $m = M.new(:orig("abc"), :from(1), :pos(2), :z(4));
    is $m.Str, 'b', 'a subclass of Match is built the same way';
    is $m.z, 4, 'and keeps its own attribute';
    my grammar Pos { method TOP { self.new(:orig(self.orig), :pos(2), :from(0)) } }
    is Pos.parse('ab').Str, 'ab', 'a TOP that answers self.new(...)';
}
