use Test;

# #20094: an exception thrown by `.sort`'s comparator, key extractor or the
# `Str` a default-order sort dispatches ends the sort and propagates; the sort
# used to finish as if the call had answered Nil.
plan 13;

throws-like { (3, 1, 2).sort({ die "key" }) }, X::AdHoc, message => 'key',
    'a dying key extractor';
throws-like { (3, 1, 2).sort(-> $a, $b { die "cmp" }) }, X::AdHoc, message => 'cmp',
    'a dying comparator';
throws-like { sort -> $a, $b { die "listop" }, (3, 1, 2) }, X::AdHoc, message => 'listop',
    'the sort listop';
throws-like { (3, 1, 2).sort({ .foo }) }, X::Method::NotFound,
    'a key method that does not exist';
throws-like { (3, 1, 2).sort(:k, -> $a, $b { die "k" }) }, X::AdHoc, message => 'k',
    'a dying comparator with :k';
throws-like { (3, 1, 2).sort(:k, { die "kk" }) }, X::AdHoc, message => 'kk',
    'a dying key extractor with :k';

{
    my $calls = 0;
    try (5, 4, 3, 2, 1).sort(-> $a, $b { $calls++; die "once" });
    is $calls, 1, 'the first failing comparison ends the sort';
}

class S { has $.v; method Str { die "str" if $!v == 2; ~$!v } }
throws-like { (S.new(:v(1)), S.new(:v(2))).sort.list }, X::AdHoc, message => 'str',
    'a dying Str in the default order';
{
    my @a = S.new(:v(1)), S.new(:v(2));
    throws-like { for @a.sort { } }, X::AdHoc, message => 'str',
        'a dying Str in an Array sort handing out element containers';
}

sub caught { my @x = (3, 1, 2).sort({ die "c" }); return "ok"; CATCH { default { return "caught" } } }
is caught(), 'caught', 'a CATCH that returns from the routine';

is-deeply (3, 1, 2).sort({ -$_ }), (3, 2, 1), 'a key extractor that lives';
is-deeply (3, 1, 2).sort(-> $a, $b { $a <=> $b }), (1, 2, 3), 'a comparator that lives';
is-deeply <b a c>.sort(:k, *.ord), (1, 0, 2), 'a key extractor with :k that lives';
