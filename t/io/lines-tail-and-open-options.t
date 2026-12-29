use Test;

# Methods that need every line of a file, and the options of `open`.

plan 20;

my $path = $*TMPDIR.add("mutsu-lines-tail-{$*PID}-{now.to-posix[0].Int}");
LEAVE { try $path.unlink if $path }
$path.spurt("a b\nc d\ne f\n");

is $path.lines.tail, 'e f', '.lines.tail of a path';
is $path.words.tail, 'f', '.words.tail of a path';
is-deeply $path.lines.tail(2).List, ('c d', 'e f'), '.lines.tail(2)';
is $path.lines(-1).elems, 3, 'a negative limit of a path is no limit';

{
    my $fh = $path.open;
    is $fh.lines.tail, 'e f', '.lines.tail of a handle';
    $fh.close;
}
{
    my $fh = $path.open;
    my @r;
    @r.push($fh.lines);
    is @r.raku, '[("a b", "c d", "e f").Seq,]', 'the lines kept in an array are shown';
    $fh.close;
}
{
    my $fh = $path.open(:exclusive);
    isa-ok $fh, IO::Handle, ':exclusive without :create opens a file that exists';
    $fh.close;
    my $w = open($path, :w, :exclusive);
    isa-ok $w, Failure, ':w creates, so :exclusive refuses the file';
    $w.so;
    is $path.lines.elems, 3, 'and the file is as it was';
}
{
    my $fh = $path.open;
    is $fh.out-buffer, 1, 'the default of .out-buffer';
    $fh.close;
    $fh = $path.open(:out-buffer);
    is $fh.out-buffer, 8192, ':out-buffer';
    $fh.close;
    $fh = $path.open(:!out-buffer);
    is $fh.out-buffer, 0, ':!out-buffer';
    $fh.close;
    $fh = $path.open(:out-buffer(10));
    is $fh.out-buffer, 10, ':out-buffer(10)';
    $fh.close;
}
{
    my $fh = $path.open(:a);
    dies-ok { $fh.write('text') }, '.write refuses a Str';
    dies-ok { $fh.write(5) }, '.write refuses an Int';
    ok $fh.write('g'.encode), '.write takes a Blob';
    $fh.close;
    is $path.slurp, "a b\nc d\ne f\ng", 'only the Blob is written';
}
{
    my $fh = $path.open;
    my $lock = $fh.lock;
    isa-ok $lock, Failure, 'an exclusive lock of a handle for reading fails';
    isa-ok $lock.exception, X::IO::Lock, 'with X::IO::Lock';
    is $lock.exception.lock-type, 'blocking, exclusive', 'which knows the kind of lock';
    $lock.so;
    $fh.close;
}
