# A nested method captures an uppercase-named scalar

A `method` declared inside another method's body now closes over an
uppercase-named scalar of that body (`my $Xb`) as it does over `$xb`. Scalars
are stored sigil-less, so `Xb` looked like a type name to the capture filter
and was dropped; the nested method then read `(Any)`. The capture now keeps a
sigil-less uppercase key the body reads as a variable (a bareword type read is
no free variable), and boxes it into the shared cell unless it holds a type or
a routine.
