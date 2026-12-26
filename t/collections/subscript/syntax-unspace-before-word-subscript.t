use v6;
use Test;

# #24491: an unspace may stand before a `«…»` and a `<<…>>` subscript.

plan 7;

my %h = a => 1, b => 2;
my $k = 'b';
is %h\«a», 1, 'a backslash alone';
is %h\ «a», 1, 'and a space';
is %h\
    «$k», 2, 'and a newline; the subscript interpolates';
is %h\#`(comment)«a», 1, 'and a comment';
is %h\<<a>>, 1, '<<…>>';
is %h\  <<$k>>, 2, '<<…>> after spaces';
is-deeply (-1, 2)\».abs, (1, 2), 'a hyper method call';
