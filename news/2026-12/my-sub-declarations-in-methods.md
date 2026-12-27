# Declaring a `my sub` in a method costs less

A method or a closure that declares a `my sub` bound every outer variable the
sub reads again at each declaration, although a lookup by name finds the same
variable. Only a sub that keeps its outer variables in a table of its own does
this now. Text::CSV declares four such subs for each line it parses.
