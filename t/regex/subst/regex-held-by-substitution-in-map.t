use v6;
use Test;

# A substitution holds the `my regex` of the scope it is written in, also when
# its block runs after that scope has ended (#24846).

plan 7;

sub strings($seq) { $seq.map(*.Str).join('|') }

{
    my regex digits { \d+ }
    is strings(<a1 b2>.map({ S:g/ <digits> // with $_ })), 'a|b', 'S/// under `with` in a map block';
    is strings(<a1 b2>.map({ S/<digits>/-/ })), 'a-|b-', 'S/// of the topic in a map block';
    is strings(<a1 b2>.map({ my $c = $_; $c ~~ s/<digits>/-/; $c })), 'a-|b-', 's/// in a map block';
    is strings(<a1 b2>.map({ m/<digits>/ ?? ~$<digits> !! 'none' })), '1|2', 'm// in a map block';
    is <ab c1>.first({ S/<digits>/X/ eq 'cX' }), 'c1', 'S/// in the block of first';
}

sub later { my regex r { a }; <ab ca>.map({ S/<r>/X/ }) }
my regex r { b }
is strings(later()), 'Xb|cX', 'the rule is the one of the scope, not the caller\'s';

sub closing($x) { my regex own { $x }; <ab ca bb>.map({ S/<own>/X/ }) }
is strings((|closing('a'), |closing('b'))), 'Xb|cX|bb|aX|ca|Xb', 'each call\'s rule keeps its variables';
