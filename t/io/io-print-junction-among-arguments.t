use Test;

# print and put join several arguments as native strings, which a Junction
# among them is not. A lone Junction autothreads.

plan 6;

my $message = 'This type cannot unbox to a native string: P6opaque, Junction';
throws-like { print 'a', all(3, 4) }, Exception, :$message, 'print';
throws-like { put 'a', any(3, 4) }, Exception, :$message, 'put';
throws-like { $*OUT.print('a', all(3, 4)) }, Exception, :$message, '$*OUT.print';
throws-like { $*OUT.put('a', all(3, 4)) }, Exception, :$message, '$*OUT.put';

my $f = $*TMPDIR.add("mutsu-print-junction-$*PID");
{
    my $h = $f.open(:w);
    $h.print(all(3, any(4, 5)));
    $h.close;
}
is $f.slurp, '345', 'a lone Junction prints each eigenstate';
{
    my $h = $f.open(:w);
    $h.put(all(3, 4));
    $h.close;
}
is $f.slurp, "3\n4\n", '... on a line each with put';
$f.unlink;
