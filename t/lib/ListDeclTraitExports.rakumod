unit module ListDeclTraitExports;

# `our (...) is export`: every variable of the group is exported (#20473).
our (%type-class, @origins, $count) is export;
%type-class<x> = 'X';
@origins.push: 'a';
$count = 2;

our ($tagged) is export(:extra);
$tagged = 'tag';
