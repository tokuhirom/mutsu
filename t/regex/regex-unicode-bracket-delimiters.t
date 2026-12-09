use Test;

# Every Unicode bracket pair Raku quotes with delimits `rx`, `m`, `s` and
# `tr` too, and nests like `{}` (Text::Slugify's `rx« (\& \w+ ';') »`).

plan 10;

ok '&amp;' ~~ rx« (\& \w+ ';') », 'rx«…» with whitespace inside';
is ~$0, '&amp;', 'its capture';
is ~('ab' ~~ m«b»), 'b', 'm«…»';
is ~('x' ~~ rx「x」), 'x', 'rx「…」';
is ~('x' ~~ rx‹x›), 'x', 'rx‹…›';
is ~('a«b»c' ~~ rx«a\«b\»c»), 'a«b»c', 'escaped delimiters inside rx«…»';

{
    my $s = 'ab';
    $s ~~ s«b» = 'd';
    is $s, 'ad', 's«…» = …';
}
{
    my $s = 'ab';
    $s ~~ tr«b»«c»;
    is $s, 'ac', 'tr«…»«…»';
}
is (TR«a»«z» given 'abc'), 'zbc', 'TR«…»«…»';

my @a = 1, 2;
is-deeply (@a »+« @a), [2, 4], 'a hyper operator is not a delimiter';
