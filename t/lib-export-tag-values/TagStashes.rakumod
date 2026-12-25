class TagStashes { }
my sub subs-for($d) { %( who => sub { $d }, whn => sub ($x) { "$d$x" } ) }
my constant %S = subs-for("std");
my constant %E = subs-for("ext");
my package EXPORT::extended { our &who = %E<who>; our &whn = %E<whn>; }
my package EXPORT::standard { our &who = %S<who>; our &whn = %S<whn>; }
my package EXPORT::DEFAULT  { our &who = %S<who>; our &whn = %S<whn>; }
