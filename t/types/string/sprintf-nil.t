use Test;

# `%s` asks a Nil for its string: the empty one, with a warning.

plan 8;

sub warned(&code) {
    my @said;
    my $answer = do {
        CONTROL { when CX::Warn { @said.push: .message; .resume } }
        code();
    }
    $answer, @said;
}

for 'sprintf("%s", Nil)'  => { sprintf("%s", Nil) },
    'Nil.fmt("%s")'       => { Nil.fmt("%s") },
    '"%s".sprintf(Nil)'   => { "%s".sprintf(Nil) } -> (:key($name), :value(&code)) {
    my ($answer, $said) = warned(&code);
    is $answer, '', "$name is empty";
    ok $said.elems, "$name warns";
}

{
    my ($answer, $said) = warned({ (Nil, 1).fmt("<%s>") });
    is $answer, '<> <1>', 'a Nil among the elements of a list';
    ok $said.grep('Use of Nil in string context'), 'it warns there, too';
}
