use v6;
use Test;

plan 21;

sub given-readonly($source) { given $source { $_ = 5 }; $source }
sub with-readonly($source) { with $source { $_ = 5 }; $source }
is (try given-readonly(1)) // 'died', 'died', 'given topic inherits a readonly source binding';
is (try with-readonly(1)) // 'died', 'died', 'with topic inherits a readonly source binding';
sub readonly-transliterate($source) { given $source { tr/a/Z/ } }
throws-like { readonly-transliterate('abc') }, X::AdHoc,
    'tr/// reports a readonly source binding as a readonly variable';

my $given-source = 1;
given $given-source { $_ := 5; is $_, 5, 'given topic sees its new binding' }
is $given-source, 1, 'rebinding a given topic leaves its original source unchanged';

my $with-source = 1;
with $with-source { $_ := 5; is $_, 5, 'with topic sees its new binding' }
is $with-source, 1, 'rebinding a with topic leaves its original source unchanged';

my $old-source = 'abc';
my $new-source = 'cab';
given $old-source { $_ := $new-source; tr/a/Z/ }
is $old-source, 'abc', 'a rebound topic no longer writes to its former source';
is $new-source, 'cZb', 'a rebound topic writes through its new source';

my $literal-source = 'abc';
given $literal-source {
    $_ := 'cab';
    throws-like { $_ = 'new' }, X::AdHoc, 'a topic rebound to a value is immutable';
    throws-like { tr/a/Z/ }, X::Assignment::RO, 'tr/// refuses a topic rebound to a value';
}
is $literal-source, 'abc', 'a rejected write leaves the old source unchanged';

my @elements = 1, 2;
given @elements[0] { $_ := 5 }
is @elements.raku, '[1, 2]', 'rebinding an element topic leaves the element unchanged';
given @elements[0] { $_ = 5 }
is @elements.raku, '[5, 2]', 'assigning an element topic still updates the element';

my $outer = 1;
my $inner = 2;
given $outer { given $inner { $_ := 9 }; $_ = 4 }
is $outer, 4, 'a nested topic rebind does not detach the outer topic';
is $inner, 2, 'a nested topic rebind detaches only its own source';

my $expression-source = 1;
my $expression-value = do given $expression-source { $_ := 5; $_ };
is $expression-source, 1, 'a do given rebind leaves its source unchanged';
is $expression-value, 5, 'a do given expression returns the rebound topic';

my $given-text = 'abc';
given $given-text { tr/a/Z/ }
is $given-text, 'Zbc', 'tr/// writes through a given topic';

my $with-text = 'abc';
with $with-text { tr/a/Z/ }
is $with-text, 'Zbc', 'tr/// writes through a with topic';

class AttributeTopic {
    has $!text = 'abc';
    method transliterate { given $!text { tr/a/Z/ }; $!text }
}
is AttributeTopic.new.transliterate, 'Zbc', 'tr/// writes through an attribute topic';

# vim: expandtab shiftwidth=4
