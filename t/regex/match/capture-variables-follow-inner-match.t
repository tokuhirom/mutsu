use Test;

# In 6.d a block shares its routine's `$/`: after a call of a closure that
# matched, `$0` and `$<k>` are those of its match (#25026).

sub positional { "abc" ~~ /(b)/; my &f = { "xyz" ~~ /(x)/ }; f(); ~$0 }
is positional(), "x", 'a positional capture';

sub named { "abc" ~~ /$<k>=(b)/; my &f = { "xyz" ~~ /$<k>=(x)/ }; f(); ~$<k> }
is named(), "x", 'a named capture';

sub fewer { "abc" ~~ /(b)(c)/; my &f = { "xyz" ~~ /(x)/ }; f(); $1 }
is-deeply fewer(), Nil, 'a capture the last match does not have';

sub failed { "abc" ~~ /$<k>=(b)/; my &f = { "xyz" ~~ /(q)/ }; f(); ($0, $<k>) }
is-deeply failed(), (Nil, Nil), 'a match that failed leaves none';

sub global { "abc" ~~ /(b)/; my &f = { "xyz" ~~ m:g/(.)/ }; f(); ~$1 }
is global(), "y", 'the matches of :g';

sub calls(&c) { "hhh" ~~ /(h)/; c(); ~$0 }
sub elsewhere { "abc" ~~ /(b)/; my $own = calls({ "xyz" ~~ /(x)/ }); "$own $0" }
is elsewhere(), "h x", 'called from another routine, which keeps its own';

sub in-regex { my &f = { $/ }; my $seen; "ab" ~~ /(a) { $seen = ~$0 }/; $seen }
is in-regex(), "a", 'a code block of a regex reads the match so far';

done-testing;
