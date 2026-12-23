use Test;

# `.get` leaves the file position right after the record it read.

plan 20;

my $path = $*TMPDIR.add("mutsu-get-position-{$*PID}.txt");
LEAVE $path.unlink;

my $long = 'x' x 5000;
$path.spurt("ab\ncde\n$long\n\nlast");

{
    my $fh = $path.open;
    is $fh.get, 'ab', 'the first line';
    is $fh.tell, 3, '... and the position after it';
    is $fh.get, 'cde', 'the second line';
    is $fh.tell, 7, '... and the position after it';
    is $fh.get, $long, 'a line longer than a block';
    is $fh.tell, 5008, '... and the position after it';
    is $fh.get, '', 'an empty line';
    nok $fh.eof, 'not at the end yet';
    is $fh.get, 'last', 'a last line with no newline';
    ok $fh.eof, 'at the end';
    nok $fh.get.defined, 'nothing after it';
    $fh.seek(3, SeekFromBeginning);
    is $fh.get, 'cde', 'a seek back is seen';
    is $fh.read(3).decode, 'xxx', '... and a read goes on from there';
    $fh.close;
}
{
    my $fh = $path.open(:!chomp);
    is $fh.get, "ab\n", 'an unchomped line';
    is $fh.lines[0], "cde\n", '... and .lines goes on after it';
    $fh.close;
}
{
    $path.spurt("a--b-c--d");
    my $fh = $path.open(:nl-in('--'));
    is $fh.get, 'a', 'a separator of two characters';
    is $fh.get, 'b-c', '... half of which is no separator';
    is $fh.get, 'd', '... and the rest';
    $fh.close;
}
{
    # A separator that straddles two blocks.
    $path.spurt('y' x 511 ~ "--tail");
    my $fh = $path.open(:nl-in('--'));
    is $fh.get.chars, 511, 'a separator across a block boundary';
    is $fh.get, 'tail', '... is consumed whole';
    $fh.close;
}
