use Test;

# A `Str` value stringified to an owned string copies its body directly. The
# body may be flat, a strand list built by `~`, or a slice: each must copy to
# exactly its text wherever a native string is taken from it.

plan 6;

my $flat = "plain text";
my %h{Str};
%h{$flat} = 1;
is %h.keys.join, "plain text", 'a flat body as a hash key';

my $strand = "";
$strand ~= "ab" for ^600;
is $strand.chars, 1200, 'a strand-built string keeps its length';
my %s;
%s{$strand} = 1;
is %s.keys[0].chars, 1200, 'a strand-built body as a hash key';

my $slice = $strand.substr(10, 7);
is "[$slice]", "[ababab" ~ "a]", 'a substr slice interpolated';
is ($slice, "x").join("|"), "ababab" ~ "a|x", 'a slice joined';

my $uni = "naïve café";
is "<$uni>", "<naïve café>", 'a non-ASCII body copies whole';
