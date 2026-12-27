unit module PodLinesInStrings;

my $text = 'first
=finish
last
=begin pod
no Pod
=end pod
';

our sub text() { $text }
our sub blocks() { $=pod.elems }
our sub data() { $=finish }

=begin code
=finish
=end code

=finish
the data
=begin pod
=end pod
