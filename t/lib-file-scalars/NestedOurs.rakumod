# The same names as `our` variables of the file and of packages inside it.
unit module NestedOurs;
our $n = 1;
our @a = 1, 1;
our %h = k => 1;
module In {
    our $n = 20;
    our @a = 20, 21;
    our %h = k => 20;
    our sub shown { "$n @a[] %h<k>" }
    our sub step { $n++; @a[0]++; %h<k>++; shown() }
    our sub put { $n = 50; @a = 50, 51; %h = k => 50; shown() }
    our sub add { $n += 2; @a.push(7); %h<k> += 2; shown() }
    our sub block { { $n ~= "b" }(); (1, 2).map({ $n ~= $_ }).eager; $n }
    our sub inner { sub i { $n = 8; @a[1] = 9 }; i(); shown() }
    our sub default($v = $n) { $v }
    module Deep {
        our $n = 300;
        our sub shown { "$n @a[]" }
        our sub step { $n++; shown() }
    }
}
class Cls {
    our $n = 4000;
    our sub step { $n++; $n }
    method m { $n++; $n }
}
our sub shown { "$n @a[] %h<k>" }
our sub step { $n++; @a[0]++; %h<k>++; shown() }
