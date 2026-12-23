use Test;

plan 3;

my class Box {
    has Any:D $.value is required;
    submethod BUILD(::?CLASS:D: :$!value) {
        $!value
    }
}

# The omitted argument assigns `Any` to the attribute, which the type refuses.
throws-like { Box.new }, X::TypeCheck::Assignment, symbol => '$!value',
    'an omitted argument is refused with ::?CLASS:D: BUILD signature';

lives-ok { Box.new(value => 42) },
    'constructor works when required value is provided';

is Box.new(value => 42).value, 42, 'public accessor returns provided value';
