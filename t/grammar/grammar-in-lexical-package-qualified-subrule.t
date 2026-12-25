use Test;

# A rule of a grammar inside a lexical package, called by its long name
# (https://github.com/tokuhirom/mutsu/issues/24243).

plan 8;

my module Out {
    our grammar In { token as { a+ } }
    our module Mid { our grammar Deep { token bs { b+ } } }
}
ok 'aaa' ~~ /^ <Out::In::as> $/, 'a grammar of a my module';
nok 'aab' ~~ /^ <Out::In::as> $/, 'and its rule decides';
ok 'bbb' ~~ /^ <Out::Mid::Deep::bs> $/, 'two packages deep';

my class Holder { our grammar In { token as { c+ } } }
ok 'ccc' ~~ /^ <Holder::In::as> $/, 'a grammar of a my class';

grammar User {
    token TOP { <x=Out::In::as> }
    token quiet { <.Out::In::as> }
}
is ~User.parse('aaa')<x>, 'aaa', 'under a name of its own, in another grammar';
is ~User.parse('aa', :rule<quiet>), 'aa', 'with no capture';

{
    my module Out { our grammar In { token as { d+ } } }
    ok 'ddd' ~~ /^ <Out::In::as> $/, 'a block\'s package of the same name is the nearer one';
}
ok 'aaa' ~~ /^ <Out::In::as> $/, 'and is gone after the block';
