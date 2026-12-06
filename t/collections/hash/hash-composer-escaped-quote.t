use Test;

# Reduced from Algorithm::AhoCorasick's locate test. A later string contains
# an apostrophe and text that resembles an implicit topic call.
my $hash = {'It\'s a piece of cake' => [10]};
is $hash.^name, 'Hash', "a later string doesn't change the composer, .locate";
is-deeply $hash{"It's a piece of cake"}, [10], 'the escaped quote is in the key';

my $literal = {'a\'$^b' => 1};
is $literal.^name, 'Hash', 'a placeholder spelling in a quoted key is literal';
is $literal{q[a'$^b]}, 1, 'the placeholder spelling is preserved in the key';

is {'a\\' => $_}.^name, 'Block', 'a closing quote after an escaped backslash stays visible';

done-testing;
