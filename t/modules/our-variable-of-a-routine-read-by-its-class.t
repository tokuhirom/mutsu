use Test;

# A class in a routine reads the `our` variable of that routine, not the file's
# variable of the same name (#25789). The code is not run by EVAL on purpose.

plan 2;

my $z = 3;
module M903 {
    sub s903 {
        our $z = 38;
        class C903 {
            our sub g903 { my &c = { $z }; c() }
            our sub h903 { $z }
        }
    }
    s903
}
is M903::C903::g903, 38, 'from a block in a sub of the class';
is M903::C903::h903, 38, 'from the sub itself';
