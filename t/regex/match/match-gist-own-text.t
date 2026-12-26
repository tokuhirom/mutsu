use v6;
use Test;

# `Match.gist` shows the `Str` of the match, also one the class declares.
plan 8;

grammar G {
    token TOP { a <b> (c) }
    token b { b }
    method Str { "own" }
}
my $m = G.parse("abc");
is $m.gist, "｢own｣\n b => ｢own｣\n 0 => ｢own｣", 'a grammar with its own Str';
is [$m<b>,].gist, '[｢own｣]', '... inside a list';
is (a => $m<b>).gist, 'a => ｢own｣', '... and in a pair';

class M is Match { method Str { 'from ' ~ self.from } }
my $inner = M.new(orig => 'abc', from => 1, pos => 2);
is $inner.gist, '｢from 1｣', 'a class made from Match';
is Match.new(orig => 'abc', from => 0, pos => 2, list => ($inner,)).gist,
    "｢ab｣\n 0 => ｢from 1｣", '... as a capture of a plain match';

class Dies is Match { method Str { die 'no text' } }
throws-like { Dies.new(orig => 'abc', from => 0, pos => 2).gist }, X::AdHoc,
    message => 'no text', 'what the method throws';
"ab" ~~ /(.)b/;
is $/.gist, "｢ab｣\n 0 => ｢a｣", 'a plain match';
grammar OwnGist { token TOP { a }; method gist { 'mine' } }
is OwnGist.parse('a').gist, 'mine', 'a grammar with its own gist';
