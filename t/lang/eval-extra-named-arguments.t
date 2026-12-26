use Test;

# `EVAL` takes any named argument: its `proto` declares `*%_`, so a caller can
# hand it names it does not know (Rakuish passes the variables of the evaluated
# code so, #24427).

plan 6;

my @rows = 1, 2, 3;
my $width = 7;

is EVAL('@rows.elems + $width', :@rows, :$width), 10, 'names the code reads anyway';
is EVAL('7', :foo(1), :bar), 7, 'names nothing knows';
is EVAL('7', :foo(1), :lang<Raku>), 7, 'beside :lang';
is EVAL('7', :foo(1), :filename<x>), 7, 'beside :filename';
is '7'.EVAL(:foo), 7, 'the method form';
throws-like { EVAL('7', :foo, :lang<NoSuchLang>) }, X::Eval::NoSuchLang,
    'an unknown language is what is wrong, not the name';
