use Test;

# `m//` is `.match` of the left side, which searches its text. `~~ / /` asks the
# elements. What rakudo 2026.11 answers.

plan 38;

role R { method Str { 'rr' } }

is ~((1, 2) ~~ m/1 \s 2/), '1 2', 'm// searches the text of a List';
nok (1, 2) ~~ m/^2/, '... not its elements';
ok (1, 2) !~~ m/^2/, '... also under !~~';
ok (1, 2) ~~ /^2/, 'where / / asks the elements';
is ~([1, [2, 3]] ~~ m/'1 2 3'/), '1 2 3', 'an Array in an Array';
is ~((1, 2).Seq ~~ m/'1 2'/), '1 2', 'a Seq';
is ~((1..3) ~~ m/'2 3'/), '2 3', 'a Range';
is ~({ a => 1 } ~~ m/1/), '1', 'the value of a hash is in its text';
is ~((a => 1) ~~ m/a \s 1/), "a\t1", 'a Pair';
is ~(set(<a>) ~~ m/a/), 'a', 'a Set';
is ((1, 2) ~~ m:g/\d/)».Str.join(','), '1,2', 'm:g finds each in the text';
is ~((3, 1) ~~ m:2nd/\d/), '1', 'm:2nd counts in the text';
{
    my @a = <x y>;
    ok @a ~~ m/(x) \s (y)/, 'the captures of a match across elements';
    is "$0-$1", 'x-y', '... are set';
    is @a.raku, '["x", "y"]', '... and the array is as it was';
}

is ~(((1, 2) but '3') ~~ m/\w/), '3', 'm// searches the string mixed into a List';
is (((1, 2) but '3') ~~ m:g/\w/)».Str.join, '3', '... also with an adverb';
ok ((1, 2) but '3') ~~ /1/, '... and / / asks the elements';
is ~(((1, 2) but R) ~~ m/r+/), 'rr', 'the Str of a role mixed in';
nok ((1, 2) but R) ~~ m/1/, '... hides the elements';

# Without a left side it is `$_` that is searched
{
    $_ = (1, 2);
    is ~m/'1 2'/, '1 2', 'm// alone';
    is ~$/, '1 2', '... sets $/';
    is (m:g/\d/).elems, 2, 'm:g alone';
    ok so /'1 2'/, 'the truth of a regex';
    nok so /^2/, '... does not ask the elements';
    is (/^2/ ?? 'yes' !! 'no'), 'no', '... nor does a condition';
    my $r = /'1 2'/;
    ok $r.Bool, '... nor the .Bool of a regex in a variable';
    ok $_ ~~ /^2/, 'with a left side the elements are asked';
}
{
    $_ = (1, 2) but '3';
    is ~m/\w/, '3', 'm// alone searches the string mixed in';
    nok so /1/, 'so does the truth of a regex';
}
{
    my @seen;
    for (1, 2), (3, 4) {
        when /^4/ { @seen.push: 'elements' }
        when m/'1 2'/ { @seen.push: 'text' }
    }
    is @seen.join(','), 'text,elements', '`when / /` asks the elements, `when m//` the text';
}
is ((1, 2), (3, 4)).grep({ m/'1 2'/ }).elems, 1, 'm// in a .grep block';
is ((1, 2), (3, 4)).map({ so /'1 2'/ }).join(','), 'True,False', 'a regex in a .map block';

# What is no list is searched as before
ok 'abc' ~~ m/b/, 'a string';
ok 123 ~~ m/2/, 'a number';
is ~(('abc' but '3') ~~ m/\w+/), 'abc', 'a string with a string mixed in: its own characters';
is ((<5> but '7') ~~ m:g/\w/)».Str.join, '5', 'an allomorph as it was written';
ok R.new ~~ m/r/, 'an object by its Str';
