use Test;

# Assigning to a sigilless name of an object with its own STORE calls it, also
# in a file that declares a constant.
plan 3;

class F {
    has $!v handles <Str Numeric gist> = 0;
    method STORE($v) { $!v = $v +& 255 }
}
constant bar = 5;
my \foo = F.new;
foo -= 1;
is +foo, 255, 'a compound assignment';
foo = 300;
is +foo, 44, 'a plain one';
is bar, 5, 'the constant';
