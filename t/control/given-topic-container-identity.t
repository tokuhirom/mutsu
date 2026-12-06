use Test;

# Reduced from Image::RGBA's empty text loader.
sub load-empty() {
    $_ =:= IterationEnd ?? Nil !! $_
        given (gather {}).iterator.pull-one;
}

ok load-empty() =:= Nil, 'a given topic can denote the iterator sentinel itself';
ok (do given IterationEnd { IterationEnd =:= $_ }), 'a bare topic also compares on the right';
ok (do given 42 { $_ =:= 42 }), 'a literal topic is bound directly to its value';

my $value = 42;
nok (do given $value { $_ =:= 42 }), 'the topic aliases the variable Scalar';
ok (do given $value { $_ =:= $value }), 'the topic and source name the same Scalar';

sub compare-param($param) { do given $param { $_ =:= 42 } }
nok compare-param($value), 'a readonly scalar parameter is still a container';

done-testing;
