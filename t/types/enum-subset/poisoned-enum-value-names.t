use Test;

# A value two enums share is refused alone, and the exception names the enum
# as it was written, however many enums of that name there are.
plan 6;

for 1, 2 {
    my $code = 'my enum One <pa pb>; my enum Two <pb pc>; ';
    try quietly EVAL $code ~ 'pb';
    isa-ok $!, X::PoisonedAlias, "refused ($_)";
    is $!.package-name, 'Two', "the name of the enum ($_)";
    ok $!.message.contains("'Two::pb'"), "the long name to use ($_)";
}
