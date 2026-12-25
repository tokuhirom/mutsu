use Test;

# A bare block is run where it stands, without an argument, so one that wants an
# argument dies, however deep in the value position of a sub it is.

plan 11;

my $message = 'Too few positionals passed; expected 1 argument but got 0';
sub last-block { { $^x } }
throws-like { last-block }, Exception, 'the last statement of a sub', message => $message;
sub in-block { { { $^x } } }
throws-like { in-block }, Exception, 'in a block that is the last statement', message => $message;
sub deeper { my $y = 1; { { { $^x } } } }
throws-like { deeper }, Exception, 'one block further in', message => $message;
sub in-if { if 1 { { $^x } } }
throws-like { in-if }, Exception, 'in an if block', message => $message;
sub in-else { if 0 { } else { { $^a + $^b } } }
throws-like { in-else }, Exception, 'two arguments', message => 'Too few positionals passed; expected 2 arguments but got 0';
throws-like { my $v = do { { $^x } } }, Exception, 'in a do block', message => $message;
throws-like { (sub { { { $^x } } })() }, Exception, 'in an anonymous sub', message => $message;

sub modified { { { "got $^x" } if 7 } }
is modified, 'got 7', 'the block of a statement modifier gets its value';
sub branch { if 7 { "got $^x" } }
is branch, 'got 7', 'as an if block does';
sub looped { my @r; { { @r.push: $^x } for 1, 2 }; @r }
is looped.join(','), '1,2', 'and the block of a for';
sub plain { { { 5 } } }
is plain, 5, 'a block without a placeholder is run';
