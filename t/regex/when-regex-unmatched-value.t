use Test;

# The value of a `when` whose matcher fails: False for a literal, Nil for a
# regex, whatever the topic is (#24636).

plan 8;

my $body = 2;

for "b" { my $r = do when /a/ { $body }; is-deeply $r, Any, 'a regex: Nil, which resets the variable' }
is-deeply (given "b" { when /a/ { $body } }), Nil, 'the block answers the Nil';
is-deeply (given "a" { when /a/ { $body } }), 2, 'a match runs the body';
for "x" { my $r = do when 1 { $body }; is-deeply $r, False, 'a number' }
for "x" { my $r = do when "a" { $body }; is-deeply $r, False, 'a string' }
for Any { my $r = do when "a" { $body }; is-deeply $r, False, 'an undefined topic' }
for Str { my $r = do when 1 { $body }; is-deeply $r, False, 'a type object as the topic' }
for 5 { my $r = do when 1..3 { $body }; is-deeply $r, False, 'a range' }
