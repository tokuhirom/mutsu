use Test;

# A mark belongs to the character before it, and a byte that `utf8-c8` marks as
# not valid is one character that nothing composes with (#23511).

plan 26;

{
    my $a = 775;
    my @m = [$a],;
    is-deeply (111, $a).chrs.ords.List, (559,), 'chrs of a variable among the elements';
    is-deeply (111, |@m[0]).chrs.ords.List, (559,), '... of the elements of an array';
    my %h = :$a;
    is-deeply %h.values.chrs.ords.List, (775,), '... of the values of a hash';
    is (65, 775).chrs.ord, 550, 'a mark given to chrs composes';
}

{
    my $q = 'q';
    my $marked = "q\x[301]";
    nok $marked ~~ /$q/, 'an interpolated letter is not a marked one';
    nok $marked ~~ /"$q"/, '... nor in a quoted interpolation';
    nok $marked ~~ /$q b?/, '... nor before an optional atom';
    nok "a$marked" ~~ /a$q/, '... nor after another atom';
    is "{$marked}q".match(/$q/).from, 1, 'the unmarked one is found';
    ok $marked ~~ /$marked/, 'a marked one matches itself';
    ok $marked ~~ /"$marked"/, '... quoted too';
    my $empty = '';
    ok $marked ~~ /$empty/, 'an empty value matches';
}

{
    my $byte = Buf.new(254).decode('utf8-c8');
    my $s = 'a' ~ $byte ~ "\x[301]";
    is $s.chars, 3, 'a mark does not compose with a marked byte';
    is-deeply $s.ords.List, (97, 0x10FFFD, 120, 70, 69, 769), '... and its ords say so';
    is $s.encode('utf8-c8').list, (97, 254, 204, 129), '... and the byte comes back';
    is ("a$byte" ~ "\x[301]").encode('utf8-c8').list, (97, 254, 204, 129), '... interpolated';
    is ($byte, "\x[301]").join.chars, 2, '... joined';
    my $grown = $byte;
    $grown ~= "\x[301]";
    $grown ~= "\x[323]";
    is $grown.encode('utf8-c8').list, (254, 204, 163, 204, 129), '... appended, mark after mark';
}

{
    my $utf8 = Encoding::Registry.find('utf8');
    ok $utf8 === Encoding::Registry.find('UTF8'), 'an encoding is one object';
    ok $utf8 === Encoding::Registry.find('utf-8'), '... under another name';
    nok $utf8 === Encoding::Registry.find('utf16'), '... and not that of another encoding';
}

{
    my $uni = Uni.new(1, 2, 3);
    is-deeply $uni[*-2 .. *].List, (2, 3), 'the last codepoints of a Uni';
    is-deeply $uni[*-2 .. *-1].List, (2, 3), '... with both ends counted from the end';
    is-deeply $uni[*-2, *-1].List, (2, 3), '... one by one';
    is-deeply $uni[1 .. *].List, (2, 3), '... from a place';
    is $uni[*-1], 3, 'the last one';
}
