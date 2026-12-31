use Test;

# The `our sub`s of a class in a routine or a block read the variables of that
# routine or block, not the file's or the caller's of the same name (#25789). The code is not run by EVAL on purpose.

plan 8;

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

my %h = a => 3;
{
    my %h = a => 11;
    my @a = 1, 2;
    class C911 {
        our sub hash { %h<a> }
        our sub array { @a.push(3); @a.join(' ') }
    }
}
is C911::hash, 11, 'the hash of a block';
{
    my %h = a => 5;
    is C911::hash, 11, 'also beside one of the caller';
}
is C911::array, '1 2 3', 'the array of a block';
is C911::array, '1 2 3 3', '... is the same one in the next call';

sub routine {
    my $z = 1;
    my @a = 1, 2;
    class C915 { our sub both { "$z @a[]" } }
    C915::both()
}
is routine(), '1 1 2', 'the variables of a routine, in its first call';
is routine(), '1 1 2', '... and in the next';
