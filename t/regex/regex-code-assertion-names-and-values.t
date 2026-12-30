use Test;

plan 17;

# What a `<?{ … }>` of a grammar can name, and what it is worth.

class A::S { }
class Cu is A::S { }

grammar Known {
    token n   { \w+ }
    token TOP { <n> <?{ my $t = $<n>.Str; given 1 { when ::($t) ~~ A::S { True }; default { False } } }> }
}
ok Known.parse('Cu').so, 'a type of the program behind a lookup';

module M {
    our grammar Inner {
        token TOP { (\w+) <?{ given 1 { when ::('Cu') ~~ Cu { True }; default { False } } }> }
    }
}
ok M::Inner.parse('Cu').so, 'and from a grammar in a module';

grammar Adverbs {
    regex global  { (\w+) <?{ my $t = 'axbx'.subst(/x/):g; $t eq 'ab' }> }
    rule  string  { (\w+) <?{ my $t = 'axbx'.subst('x', '-'):g; $t eq 'a-b-' }> }
    token capture { (\w+) <?{ my $t = $0.Str.subst(/u/):g; $t eq 'C' }> }
    token negated { (\w+) <!{ my $t = 'axbx'.subst(/x/):g; $t eq 'ab' }> }
}
ok  Adverbs.parse('Cu', :rule<global>).so,  'an adverb behind a method call, in a regex';
ok  Adverbs.parse('Cu', :rule<string>).so,  'in a rule';
ok  Adverbs.parse('Cu', :rule<capture>).so, 'in a token that reads a capture';
nok Adverbs.parse('Cu', :rule<negated>).so, 'in a negated assertion';

sub quiet(&code) {
    my $*OUT = class { method print(*@) { True }; method say(*@) { True }; method flush { } }.new;
    code()
}

ok  quiet({ so 'a' ~~ /a <?{ say 3 }>/ }),   'say is true';
ok  quiet({ so 'a' ~~ /a <?{ put 3 }>/ }),   'put is';
ok  quiet({ so 'a' ~~ /a <?{ print '' }>/ }), 'print is';
nok quiet({ so 'a' ~~ /a <!{ say 3 }>/ }),   'and so the negated assertion fails';
ok  quiet({ so 'a' ~~ /a <?{ my $x = 1; say $x }>/ }), 'as the last of several statements';
nok quiet({ so 'a' ~~ /a <?{ say 3; 0 }>/ }), 'not as another one';

is-deeply quiet({ try { say 6 } }),      True, 'try { say } is what say answers';
is-deeply quiet({ try { 1; print 6 } }), True, 'print';
is-deeply quiet({ try say 6 }),          True, 'without a block';

lives-ok { EVAL 'try require ::Not::Installed::Anywhere; 1' }, 'require ::Name looks when it runs';
lives-ok { EVAL 'try { require ::Not::Installed::Either }; 1' }, 'in a block too';
