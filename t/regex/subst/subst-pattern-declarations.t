use Test;

# The replacement of a substitution sees what the pattern declares, with the
# value it has at the end of the match that is replaced.

plan 14;

sub changed($text, &change) {
    $_ = $text;
    change($_);
    $_
}

is changed("ab", { s/ :my $x = "z"; a /{$x}/ }), 'zb', 'a variable in a block';
is changed("ab", { s/ :my $x = "z"; a /<$x>/ }), '<z>b', 'a variable in the text';
is changed("ab", { s[ :my $x = "z"; a ] = $x ~ "y" }), 'zyb', 'a variable in an assigned expression';
is changed("ab", { s/ :my @x = 1, 2; a /{@x.elems}/ }), '2b', 'an array';
is changed("ab", { s/ :my \y = "z"; a /{y}/ }), 'zb', 'a sigilless variable';
is changed("ab", { s/ :my constant Y = "z"; a /{Y}/ }), 'zb', 'a constant';
is changed("ab", { s/ :my sub f {"z"}; a /{f()}/ }), 'zb', 'a routine';
is changed("ab", { s/ :my &x = {"z"}; a /{x()}/ }), 'zb', 'a code variable';
is changed("ab", { s/ [:my $x = "z"; a | b ] /{$x}/ }), 'zb', 'a variable of a group';
is changed("ab", { s/ :my $x = "z"; a /{$x ~= "q"; $x}/ }), 'zqb', 'the replacement may change it';

{
    $_ = "aab";
    s:g/ :my $x = "z"; a /{$x}/;
    is $_, 'zzb', 'each match of s:g///';
    is $x, 'z', 'the variable is in scope after the substitution';
}
{
    $_ = "ab";
    is S/ :my $y = "z"; a /{$y}/, 'zb', 'S///';
}

throws-like '$_ = "ab"; s/ a /{$nosuch}/', X::Undeclared,
    'a variable nothing declares is still refused';
