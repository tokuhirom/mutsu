use Test;

# A routine declared in a value-position block (`do { ... }`) calls its
# sibling from that block, not a program-scope routine of the same name,
# even after the block has returned (#22076).
plan 3;

sub h { "top" }

my $d = do { my $x = "inner"; my sub h { $x }; my sub r2 { h() }; &r2 };
is $d(), "inner", "a do-block sub calls its capturing sibling";

my $e = do { my sub h { "inner" }; my sub r2 { h() }; &r2 };
is $e(), "inner", "a do-block sub calls its plain sibling";

is h(), "top", "the program-scope routine is unchanged";
