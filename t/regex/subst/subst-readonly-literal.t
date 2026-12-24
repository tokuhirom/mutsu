use Test;

plan 5;

# A destructive s/// that matches a string literal has no writable container,
# so it dies as an assignment to a value does.
dies-ok { 'abc' ~~ s/b/g/ }, 's/// on a matching string literal dies';
throws-like { 'abc' ~~ s/b/g/ }, Exception, message => 'Cannot assign to an immutable value',
    's/// on a string literal names the reason';

# A non-matching s/// on a literal is a no-op and must NOT throw.
lives-ok { 'xyz' ~~ s/b/g/ }, 'non-matching s/// on a literal does not throw';

# Substitution on a real variable still works and writes back.
{
    my $x = 'abc';
    $x ~~ s/b/X/;
    is $x, 'aXc', 's/// writes back to a variable';
}

# tr/// on a matching string literal also dies.
dies-ok { 'abc' ~~ tr/b/X/ }, 'tr/// on a matching string literal dies';
