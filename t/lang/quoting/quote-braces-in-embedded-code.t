use Test;

# rakudo parses the closure of a double-quoted string as code, so a brace in a
# comment, a quote construct or a regex does not end it.

plan 19;

my $x = "q}";

# Comments
is "a{ #`(}) 1 }d", 'a1d', 'an embedded comment that holds a closing brace';
is "a{ 1 #`({) }d", 'a1d', 'an embedded comment that holds an opening brace';
is "a{ 1 #`[ " ] }d", 'a1d', 'an embedded comment that holds a quote';
is "a{ 1 # }
}d", 'a1d', 'a line comment that holds a closing brace';
is "a{ 1 # don't {{
}d", 'a1d', 'a line comment that holds an apostrophe';
is "a{ '#' }d", 'a#d', 'a number sign in a string starts no comment';
is "a{ '}' ~ 5 # '
}d", 'a}5d', 'a comment after a quoted brace';

# Quote constructs
is "a{ q[}] }d", 'a}d', 'q[ ] with a closing brace';
is "a{ q{b{}c} }d", 'ab{}cd', 'q{ } with nested braces';
is "a{ <}> }d", 'a}d', 'a quote word that is a closing brace';
is "a{ <a }>[1] }d {1}", 'a}d 1', 'another closure after a word list';
is "a{ q[}] ~ "x{ q[}] ~ '' }y" }d", 'a}x}yd', 'a closure in a closure';

# Regexes
is "a{ $x ~~ /\}/ }d", 'a}d', 'a regex that matches a closing brace';
is "a{ $x ~~ /<[}]>/ }d", 'a}d', 'a character class with a closing brace';
is "a{ $x.subst(/q/, '{') }d", 'a{}d', 'an opening brace in an argument';
is "a{ (my $y = 'q') ~~ s/q/}/; $y }d", 'a}d', 'a replacement that is a closing brace';

# The other quotes
is “a{ q[}] }d”, 'a}d', 'in curly quotes';
is “a{ '}' }d”, 'a}d', 'a string in curly quotes';
is qq[a{ 1 # }
}d], 'a1d', 'in qq[ ]';
