use Base;

role Child::ProtoWord does Base::ProtoWord {
    token word:sym<check> { (\w+) <?{ accepts($0.Str) }> }
}

sub accepts(Str $word) { $word eq 'hi' }
