use Test;

# ADR-11276 §9.247: `IO::Path.add`, `child` and `sibling` join an object
# segment by the string its own `Str` answers, through their rows, whatever the
# call route: a named receiver, a literal one, a dynamic method name.

plan 10;

class Seg { method Str { 'seg' } }
class Bad { method Str { Seg.new } }

my $p = '/tmp'.IO;

is $p.add(Seg.new).Str, '/tmp/seg', 'add on a named receiver';
is $p.child(Seg.new).Str, '/tmp/seg', 'child on a named receiver';
is $p.sibling(Seg.new).Str, '/seg', 'sibling on a named receiver';
is '/tmp'.IO.add(Seg.new).Str, '/tmp/seg', 'add on a literal receiver';

my $m = 'add';
is $p."$m"(Seg.new).Str, '/tmp/seg', 'add through a dynamic name';
$m = 'sibling';
is $p."$m"(Seg.new).Str, '/seg', 'sibling through a dynamic name';

is $p.add('x', Seg.new).Str, '/tmp/x/seg', 'add mixes string and object segments';
is $p.add('a'.IO).Str, '/tmp/a', 'an IO::Path segment joins by its path';
is $p.add('x').Str, '/tmp/x', 'a plain string segment';

dies-ok { $p.add(Bad.new) }, 'a Str that answers an object dies';
