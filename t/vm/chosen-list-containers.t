use Test;

# Lists made by slip(...), a slice, a condition, an operator or a routine
# hand out the containers of their elements through list methods.
my @loops =
    'slip($a, $b)', 'slip($a, $b).reverse', 'slip($a, |($b,)).List', 'slip($a, $b).sort';
my @array-loops =
    '(1 ?? @v !! 0).reverse', '(@v if 1).sort', '(@v // 0).map({ $_ })', '(@v || 0).unique',
    '(do { @v }).reverse', 'f().reverse', 'f().map({ $_ })', '@v[0, 1].reverse';
my @stored =
    '@v[0, 1].reverse', '@v[0, 1].List', '@v[0, 1].map({ $_ })', '@v[0, 1].head(2)',
    '@v[0..*].flat', '(1 ?? @v !! 0).reverse', '(@v if 1).sort', '(@v // 0).Seq',
    '(1 ?? @v[0, 1] !! 0).reverse';

plan @loops + @array-loops + @stored + 12;

for @loops -> $list {
    is EVAL('my ($a, $b) = 2, 1; $_ = 0 for ' ~ $list ~ '; "$a$b"'), '00', "a loop over $list";
}
for @array-loops -> $list {
    is EVAL('my @v = 2, 1; sub f { @v }; $_ = 0 for ' ~ $list ~ '; @v.join'), '00',
        "a loop over $list";
}
for @stored -> $list {
    ok EVAL('my @v = 2, 1; my $q = ' ~ $list ~ '; $q[0] = 0; @v.join') eq any('20', '01'),
        "an element of a stored $list";
}

{
    my ($a, $b) = 1, 2;
    my @copy = slip($a, $b);
    @copy[0] = 9;
    is $a, 1, 'an array assigned a slip has containers of its own';
    my @array := slip($a, $b).Array;
    @array[0] = 9;
    is $a, 1, 'so does the .Array of a slip';
    my @pushed;
    @pushed.append: slip($a, $b), 3;
    $a = 8;
    is-deeply @pushed, [1, 2, 3], 'and one that a slip was appended to';
    is slip($a, $b).raku, 'slip(8, 2)', '.raku shows the values';
    is slip(|(1, 2), 3).elems, 3, 'a slipped argument';
    is slip([1, 2], 3).elems, 2, 'an Array among other arguments is one item';
    sub first-to-nine($x is rw, $) { $x = 9 }
    first-to-nine(|slip($a, $b));
    is $a, 9, 'a slip hands its containers to a call';
}
{
    my @v = 1, 2;
    is-deeply (1 ?? @v !! 0).map(* + 1).List, (2, 3), 'computed values';
    sub slip(*@a) { 'own' ~ @a.elems }
    is slip(1, 2), 'own2', 'a routine of the program called slip';
}

{
    my $s = slip(1, 2);
    my &block = { ($s, 4) };
    is block().elems, 3, 'a Slip in a captured variable spreads in a list';
}

{
    is slip((3, 1).map({ $_ }), 9).raku, 'slip((3, 1).Seq, 9)', 'a slip shows an unread Seq';
    is slip((3, 1).map({ $_ }), 9).gist, '((3 1) 9)', 'also in .gist';
}
