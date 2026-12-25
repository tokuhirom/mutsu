use Test;

# `@!a` in a method outside a class read as an empty array (RakuLaws);
# `$!a` died already.

plan 5;

for '$!a', '@!a', '%!a' -> $attribute {
    throws-like 'my $m = method { ' ~ $attribute ~ ' }; $m(1)', X::AdHoc,
        "$attribute dies", message => /'Cannot look up attributes'/;
}

class C { has @.a = 1, 2; method m { @!a.elems } }
is C.new.m, 2, 'an array attribute in its class';
dies-ok { EVAL 'my $m = method { @!a }; $m(C.new)' }, 'not from outside, on an object that has it';
