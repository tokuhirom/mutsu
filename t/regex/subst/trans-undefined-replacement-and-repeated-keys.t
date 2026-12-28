use Test;

# What `.trans` does with a replacement that is a type object, and with a key
# that is there twice (#25240).

plan 1;

subtest '.trans' => {
    is 'abca'.trans('a' => Nil), 'abca', 'Nil replaces nothing';
    is 'abca'.trans(/a/ => Any), 'abca', 'nor does Any';
    throws-like { 'abca'.trans('a' => 'x', 'b' => Nil) }, X::Str::Trans::IllegalKey,
        'Nil among several changes';
    is 'aab'.trans('aa' => 'bc', :d), 'ccb', 'the last of two equal keys counts with :d';
    is 'aab'.trans(<a a> => <b c>), 'ccb', 'and in the list form';
    is 'aab'.trans('aa' => 'bc'), 'bbb', 'the first one for two strings';
    is 'abcabc'.trans('aa' => 'bc', :c, :d), 'abbabb', 'and with :c';
}
