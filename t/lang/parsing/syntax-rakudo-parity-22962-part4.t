use Test;

# #22962, part 4: regex constructs that rakudo 2026.11 parses and
# mutsu-syntax rejected. Expectations are rakudo's.

plan 14;

ok ("ab" ~~ / <x=?before a> /)<x>:exists, '<x=?before a> aliases a lookahead';
ok ("ab" ~~ / <x=?{ 1 }> /)<x>:exists, '<x=?{ }> aliases a code assertion';
is ~("ab" ~~ / <.x=alpha> /)<x>, 'a', '<.x=alpha> is <x=alpha>';
my $m = "ab" ~~ / <x=y=alpha> /;
is ~$m<x>, 'a', '<x=y=alpha>: outer alias';
is ~$m<y>, 'a', '<x=y=alpha>: inner alias';
is ~("ab" ~~ / <x'y=alpha> /){"x'y"}, 'a', 'an alias name with an apostrophe';
is ~("ab" ~~ / a { #`( c ) 1 } b /), 'ab', 'an embedded comment in a code block';
is ~("ab" ~~ / ’a’ /), 'a', '’a’';
is ~("ab" ~~ / ”a” /), 'a', '”a”';
is ~("ab" ~~ / „a“ /), 'a', '„a“';
nok "AB" ~~ m:!i/a/, 'm:!i matches case-sensitively';
is ("aaa" ~~ m:x(2)(a)).elems, 2, 'm:x(2)(...) takes ( as its delimiter';
my regex q:!i { a }
pass 'a regex named with a negated adverb';
is ~("xa" ~~ / „a“ /), 'a', '„a“ in a longer string';
