use Test;

plan 31;

# `tr/a..e/xy/` is `.trans("a..e" => "xy")`: a short replacement list starts
# again from its first character.
{
    $_ = 'dadedeccdc';
    is TR/a..e/xy/, 'yxyxyxxxyx', 'TR/// starts the replacements again';
    is .trans('a..e' => 'xy'), 'yxyxyxxxyx', '... as .trans does';
    is TR:s/a..e/xy/, 'yxy', 'with :s the last replacement is repeated';
    is TR:d/a..e/xy/, 'x', 'with :d the rest is removed';
    tr/a..e/xy/;
    is $_, 'yxyxyxxxyx', 'tr/// changes the topic the same way';
}
{
    my $s = 'wssmmeeee';
    my $r = ($s ~~ tr/wo..e/WE/);
    is $r.after, 'WssmmEEEE', 'tr/// answers the changed string';
    is $s, 'WssmmEEEE', '... and stores it';
}

# A character is a grapheme on both sides.
{
    $_ = "a\r\nb";
    is TR/\r\n/x/, 'axb', '"\r\n" is one character';
    is TR/\n/x/, "a\r\nb", '... which "\n" does not match';
    $_ = "s\x[323]a";
    is TR/ṣ/z/, 'za', 'a letter with a mark is one character';
}

# :c replaces what is between the matches.
{
    $_ = 'hello world';
    is TR:c/a..z/_-/, 'hello-world', 'a stretch takes the replacement of the key before it';
    is TR:c/a..z/_/, 'hello_world', '... or the only one';
    is TR:c:d/a..z//, 'helloworld', 'nothing to replace with removes it';
    is TR:c:s/a..h/_/, 'he_d', ':s makes one of each stretch';
}
is '1a2b3c4'.trans('abc' => 'XYZ', :c), 'XaXbYcY', 'the replacements follow the keys';
is '1a2b3c4'.trans('abc' => 'XY', :c, :d), 'XaXbYcY', '... under :d too';
is '11a22b33c44'.trans('abc' => 'XY', :c, :s), 'XaXbYcY', '... and once for each stretch under :s';
is 'zzz'.trans('abc' => 'XY', :c), 'XXX', 'without a match it is the first replacement';
is '1a2'.trans('abc' => '', :c), 'a', 'an empty replacement';
is 'hello world! 1'.trans('a..z' => { "<$_>" }, :c), 'hello<w>world<d><d><d>',
    'a closure gets the match that ends the stretch';
is 'hello  world!'.trans(/\w+/ => '-', :c, :s), 'hello-world-', 'a regex as the key';

# A string key that looks like a regex is a string.
is '/a/'.trans('/a/' => '123'), '121', '"/a/" is three characters';
is 'x/a/y'.trans('/a/' => { "<$_>" }), 'x</><a></>y', '... also with a closure';
{
    $_ = 'x/a/y';
    is TR/\/a/zq/, 'xzqzy', 'a slash in TR///';
}
is 'hello'.trans(/l/ => 'L'), 'heLLo', 'a regex key still works';
is 'hello'.trans(/(l)/ => { "<$0>" }), 'he<l><l>o', '... with its captures';

# Ranges.
is 'abcdefg'.trans('a..c..e' => 'A..C..E'), 'ABCDEfg', 'a range that goes on';
is 'woe'.trans('wo..e' => 'WE'), 'WoE', 'a range that runs backwards is its end';
is 'a.b'.trans('..a' => '123'), '31b', 'dots at the start';
is 'a.b'.trans('ab..' => '1234'), '132', 'dots at the end';
is 'a-c'.trans('a..c' => '1..3'), '1-3', 'both sides';
