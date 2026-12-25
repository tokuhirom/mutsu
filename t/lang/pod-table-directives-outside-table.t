use Test;

# `=row`, `=column` and `=cell` belong in a table. Outside one the program is
# refused; mutsu read the code after them as Pod and did not run it (#24018).
# This file passes under both mutsu and raku.

plan 15;

sub refused(Str $code, Str $what, Str $message = 'outside of table') {
    my $error;
    { EVAL $code; CATCH { default { $error = .message } } }
    ok $error.defined && $error.contains($message), $what;
}

refused "=row\n1", '=row';
refused "=column\n1", '=column';
refused "=cell foo\n1", '=cell';
refused "=table\n=row\n1", "=row right after =table";
refused "=numtable\n=cell x\n1", "=cell right after =numtable";
refused "=begin pod\n=row\nx\n=end pod\n1", '=row in a pod block';
refused "=for row\nx\n\n1", '=for row', "may not be followed by directive 'row'";
refused "=begin row\n=end row\n1", '=begin row', "may not be followed by directive 'row'";
refused "=for cell\nx\n\n1", '=for cell';
refused "=table\n=row\n=cell a\n1", '=row after an empty =table', '=row outside of table';
refused "=for table\n=row\n1", '=row after an empty =for table', '=row outside of table';

is EVAL("=begin table\n=row\n=cell x\n=cell y\n=end table\n7"), 7, '=row in a table';
is EVAL("=begin table\n=column\n=cell x\n=end table\n7"), 7, '=column in a table';

for '=config head1 x', '=alias FOO' -> $header {
    throws-like "$header\n1", Exception, "$header is no directive",
        message => /'expects a term, but found infix = instead'/;
}
