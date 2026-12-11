use Test;

# A `BEGIN` in a role declared in a `package`, `module` or `grammar` body
# writes the program's lexical, as one in a role at the top level or in a
# class body does (#21008). The body's mainline sees the write after the role
# declaration, and so does the program after the package. Checked against
# rakudo.

plan 8;

my $n;
module A { role N { BEGIN $n = 4 } }
is $n, 4, 'a role in a module body writes a unit scalar';

my @p;
package P { role N { BEGIN @p.push: 1 } }
is-deeply @p, [1], 'a role in a package body pushes onto a unit array';

my %h;
package H { role N { BEGIN %h<a> = 1 } }
is-deeply %h, {a => 1}, 'a role in a package body writes a unit hash';

my $deep;
module B { module C { role N { BEGIN $deep = 'deep' } } }
is $deep, 'deep', 'a role in a nested module body';

my $g;
grammar G { role N { BEGIN $g = 'g' } }
is $g, 'g', 'a role in a grammar body';

my $inside;
my $seen;
module D { role N { BEGIN $inside = 7 }; $seen = $inside }
is $seen, 7, 'the module body sees the write after the role declaration';
is $inside, 7, 'and so does the program after the module';

my $own;
module E { my $m; role N { BEGIN $m = 3 }; $own = $m }
is $own, 3, 'a role writes a lexical of the module body itself';
