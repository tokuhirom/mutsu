use Test;

# A `BEGIN` in a package body that runs while the parse reads the body sees
# the package being declared as `$?PACKAGE`, as the body's own code does.
# Checked against rakudo.

plan 4;

my @seen;
class Outer {
    class Inner { BEGIN @seen.push: $?PACKAGE.^name }
    BEGIN @seen.push: $?PACKAGE.^name;
}
is-deeply @seen, ['Outer::Inner', 'Outer'], 'a class body BEGIN names its innermost class';

my $package;
package P::Q { BEGIN $package = $?PACKAGE.^name }
is $package, 'P::Q', 'a package body BEGIN names its package';

class K {
    my $name;
    BEGIN { $name = $?PACKAGE.^name }
    method name { $name }
}
is K.name, 'K', 'what it stores in the body is the package name';

my $top;
BEGIN $top = $?PACKAGE.^name;
is $top, 'GLOBAL', 'a top-level BEGIN still names GLOBAL';
