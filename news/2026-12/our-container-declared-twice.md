# `our @x` declared twice is one array

`our @q = 3; my @r := @q; { our @q = 5 }; say @r` printed `[3]`: a later
declaration of a package array or hash made a second container. Every
declaration now names the container the first one made, as `our $x` already did,
so names bound to it and routines that declare it again see one variable
(#23622).
