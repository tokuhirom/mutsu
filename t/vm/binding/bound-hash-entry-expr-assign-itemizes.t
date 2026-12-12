use Test;

# An assignment in expression context into a scalar bound to a missing hash
# entry stores the value in the entry's Scalar container, itemized, exactly as
# the statement form does (#21441). Expected answers are rakudo 2026.11's.

plan 8;

sub f($x is rw) { $x = 7 }

{
    my %h; my $p := %h<g>;
    $p //= {};
    is %h.raku, '{:g(${})}', '//= stores an itemized Hash in the entry';
    lives-ok { f($p) }, '... and the bound scalar is a writable container';
    is-deeply %h, { g => 7 }, '... whose write reaches the hash';
}

{
    my %h; my $p := %h<g>;
    ($p = {});
    is %h.raku, '{:g(${})}', 'a parenthesized assignment itemizes too';
}

{
    my %h; my $p := %h<g>;
    $p ||= [];
    is %h.raku, '{:g($[])}', '||= with an Array itemizes';
    f($p);
    is-deeply %h, { g => 7 }, '... and stays writable through an is rw parameter';
}

{
    my %h; my $p := %h<g>;
    my $z = ($p = {});
    f($p);
    is-deeply %h, { g => 7 }, 'an assignment used as a value keeps the entry container';
}

{
    my %h; my $p := %h<g>;
    ($p = 5);
    is-deeply %h, { g => 5 }, 'a plain scalar value is stored as before';
}
