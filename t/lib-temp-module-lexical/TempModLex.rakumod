# Fixture for t/modules/temp-module-lexical-restore.t (#20696): a file-scope
# lexical of a module with no package, temporized by its exported subs.
my $indent = 0;
sub tm-nest(*@c) is export { temp $indent += 2; @c.join ~ $indent }
sub tm-set() is export { temp $indent = 5; $indent }
sub tm-get() is export { $indent }
sub tm-nest-one($a) is export { temp $indent += 2; $a ~ $indent }
sub tm-set-one($a) is export { temp $indent = 5; $indent }
