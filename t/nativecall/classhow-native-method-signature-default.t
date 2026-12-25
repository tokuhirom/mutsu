use Test;

# The native `Method` objects of `.^methods` have Rakudo's signatures (#23934):
# never an empty one, a raw capture where Rakudo's method has one.

for <Int Str Array Hash Range Bool> -> $tyname {
    my $type = ::($tyname);
    my @methods = $type.^methods;
    ok @methods.elems > 0, "$tyname has native methods to check";
    my $still-empty = @methods.first(*.signature.params.elems == 0);
    ok !$still-empty,
        "$tyname has no native method left with an empty Signature()";
}

my $abs = Int.^methods.first(*.name eq 'abs');
is $abs.signature.gist, '(Int:D $:: *%_ --> Int:D)', 'an only method';
is $abs.signature.params.elems, 2, 'it has an invocant and the implicit *%_';
ok $abs.signature.params[0].invocant, 'the first param is flagged as the invocant';
nok $abs.signature.params[1].capture, 'the second param is no raw capture';

my $chars = Str.^methods.first(*.name eq 'chars');
is $chars.signature.gist, '(Cool $:: *%)', 'an inherited dispatcher';

my $push = Array.^methods.first(*.name eq 'push');
is $push.signature.gist, '($:: |)', 'a dispatcher that takes anything';
ok $push.signature.params[1].capture, 'its second param is flagged as a raw capture';

done-testing;
