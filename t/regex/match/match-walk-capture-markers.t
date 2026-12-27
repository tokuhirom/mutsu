use Test;

# Walks over a text whose matches `<(` and `)>` narrow (#25059): the next match
# is looked for where the cursor of the last one ended, not at its `.to`.

plan 30;

is "abcabc".match(/. <( . )> ./, :g).map(*.Str).join(","), "b,b", '.match(:g) goes on after the whole match';
is "abcabcabc".match(/. <( . )> ./, :x(2)).map(*.from).join(","), "1,4", '... with :x';
is "abcabcabc".match(/. <( . )> ./, :nth(2, 3)).map(*.from).join(","), "4,7", '... with :nth';
is "abcabc".match(/. <( . )>/, :g, :p(0)).map(*.Str).join(","), "b,a,c", ':p compares where the match started';
is "abcabc".match(/. <( . )>/, :g, :p(1)).map(*.Str).join(","), "c,b", '... away from the start';
is "abcabcabc".comb(/. <( . )> ./).join(","), "b,b,b", '.comb';
is "abcabc".subst(/. <( . )> ./, "-", :g), "a-ca-c", '.subst(:g)';
is "abcabc".subst(/. <( . )> ./, { "-" }, :g), "a-ca-c", '... with a block';

{
    my $s = "abcabc";
    $s ~~ s:g/. <( . )> ./-/;
    is $s, "a-ca-c", 's:g///';
}
{
    my $s = "abcabc";
    $s ~~ s:2nd/. <( . )> ./-/;
    is $s, "abca-c", 's:2nd///';
}
{
    my $s = "abcabcabc";
    $s ~~ s:x(2)/. <( . )> ./-/;
    is $s, "a-ca-cabc", 's:x(2)///';
}
{
    my $_ = "abcabc";
    is S:g/. <( . )> ./-/, "a-ca-c", 'S:g///';
}

# .trans: a key that matches with a narrowed or an empty span
is "abcabc".trans(/. <( . )> ./ => "-"), "a-ca-c", '.trans replaces what is between the markers';
is "abcabc".trans(/a <( )> b/ => "-"), "a-bca-bc", '... which may be empty';
is "abcabc".trans(/<( . )> ./ => "-"), "-b-a-c", '... at the start of the match';
is "abcabc".trans(/. <( ./ => "-"), "a-c-b-", '... at its end';
is "abc".trans(/x?/ => "-"), "-a-b-c-", 'an empty match stands before each character and at the end';
is "abc".trans(/b?/ => "-"), "-a--c-", 'a key that matches both ways';
is "abc".trans(/$/ => "-"), "abc-", 'a key that matches the end only';
is "abc".trans(/^/ => "-"), "-abc", 'a key that matches the start only';
is "a b".trans(/<<|>>/ => "|"), "|a| |b|", 'word boundaries';

# :s and :ss
{
    my $_ = "äöü";
    s:s/(\w)/X/;
    is $_, "Xöü", 's:s/// does not carry marks over';
}

# A lone Junction steps up until it matches the end
is-deeply (any(1, 2) ... 5).elems, 4, 'a sequence from a Junction ends';
is (any(1, 2) ... 5).tail, 5, '... with the endpoint';
is (any(1, 2) ... (5, 6)).tail(2).join(","), "5,6", '... and what is written after it';
is (none(0) ... 5).join(","), "5", 'a first term that matches';
is (any(1, 2) ... * > 4).elems, 4, 'a code endpoint';
is (any(1, 2) ... *).head(3).elems, 3, 'no endpoint';
is (any(8, 9) ... 5).head(200).elems, 200, 'an endpoint that is never met';
is (all(3, 5) ... 5).head(4).elems, 4, 'an all Junction needs every value to match';
