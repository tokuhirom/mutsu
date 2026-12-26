use Test;

# What a compile error says and where it points: the excerpt in front of the
# marker is compared, in addition to the message.

sub report(Str $code, Str $message, Str $pre) {
    use MONKEY-SEE-NO-EVAL;
    my $error;
    { EVAL $code; CATCH { default { $error = $_ } } }
    # An unterminated regex is a group of two errors.
    $error = $error.panic if $error ~~ X::Comp::Group;
    subtest $code.raku, {
        plan 2;
        is ($error.?message // '').words.join(' '), $message, 'message';
        is ($error.?pre // '').subst('<BOL>', ''), $pre, 'place';
    }
}

# A keyword glued to what follows, or without its block
report "loop 5", "Missing block", "loop";
report "loop -1", "Missing block", "loop";
report "repeat 5", "Missing block", "repeat";
report "do.foo", "Whitespace required after keyword 'do'", "do";
report "try.foo", "Whitespace required after keyword 'try'", "try";
report "gather.foo", "Whitespace required after keyword 'gather'", "gather";
report "loop.foo", "Whitespace required after keyword 'loop'", "loop";
report "BEGIN.foo", "Whitespace required after keyword 'BEGIN'", "BEGIN";
report "CATCH.foo", "Whitespace required after keyword 'CATCH'", "CATCH";
report "do[1]", "Whitespace required after keyword 'do'", "do";
report "do+1", "Whitespace required after keyword 'do'", "do";
report "do\{1}", "Whitespace required after keyword 'do'", "do";
report "say do\{1}", "Whitespace required after keyword 'do'", "say do";
report "BEGIN\{1}", "Whitespace required after keyword 'BEGIN'", "BEGIN";
report "loop\{last}", "Whitespace required after keyword 'loop'", "loop";
report "if\{1}", "Whitespace required after keyword 'if'", "if";
report "CATCH\{1}", "Whitespace required after keyword 'CATCH'", "CATCH";
report "say 1; CATCH;", "Whitespace required after keyword 'CATCH'", "say 1; CATCH";
report "CONTROL;", "Whitespace required after keyword 'CONTROL'", "CONTROL";
report "if;", "Whitespace required after keyword 'if'", "if";
report "try for 1", "Missing block", "try for 1";
report "do given 1", "Missing block", "do given 1";
report "gather if 1", "Missing block", "gather if 1";
report "quietly for 1", "Missing block", "quietly for 1";
report "my \$x = do for 1;", "Missing block", "my \$x = do for 1";
report "if", "Whitespace required after keyword 'if'", "if";
report "unless", "Whitespace required after keyword 'unless'", "unless";
report "for", "Whitespace required after keyword 'for'", "for";
report "given", "Whitespace required after keyword 'given'", "given";

# An infix where a term belongs
report "x 3", "Undeclared routine: x used at line 1", "";
report "xx 3", "Undeclared routine: xx used at line 1", "";
report "eq 3", "Undeclared routine: eq used at line 1. Did you mean 'Seq'?", "";
report "\% 3", "Two terms in a row", "\%";
report "ff 3", "Undeclared routine: ff used at line 1. Did you mean 'fc'?", "";
report "eqv 3", "Undeclared routine: eqv used at line 1", "";
report "before 3", "Undeclared routine: before used at line 1", "";
report "x;", "Undeclared routine: x used at line 1", "";
report "(x 3)", "Undeclared routine: x used at line 1", "";
report "\{ x 3 }", "Undeclared routine: x used at line 1", "";
report "my \$y = x 3", "Undeclared routine: x used at line 1", "";
report "f = 5", "Preceding context expects a term, but found infix = instead.", "f =";
report "say = 5", "Preceding context expects a term, but found infix = instead.", "say =";
report "sub g(*\@a) \{ }; g = 5", "Preceding context expects a term, but found infix = instead.", "sub g(*\@a) \{ }; g =";
report "say == 5", "Preceding context expects a term, but found infix == instead.", "say ==";
report "say , 5", "Preceding context expects a term, but found infix , instead.", "say ,";
report "[,,]", "Preceding context expects a term, but found infix , instead.", "[,";
report "[1,2,,]", "Preceding context expects a term, but found infix , instead.", "[1,2,,";
report "(,)", "Preceding context expects a term, but found infix , instead.", "(,";
report "\{,}", "Preceding context expects a term, but found infix , instead.", "\{,";
report "say (,1)", "Preceding context expects a term, but found infix , instead.", "say (,";

# A prefix without its operand
report "-..5", "Prefix - requires an argument, but no valid term found. Did you mean - to be an opening bracket for a declarator block?", "-";
report "+..5", "Prefix + requires an argument, but no valid term found. Did you mean + to be an opening bracket for a declarator block?", "+";
report "so..5", "Prefix so requires an argument, but no valid term found. Did you mean so to be an opening bracket for a declarator block?", "so";
report "!=5", "Prefix ! requires an argument, but no valid term found. Did you mean ! to be an opening bracket for a declarator block?", "!";
report "~=5", "Prefix ~ requires an argument, but no valid term found. Did you mean ~ to be an opening bracket for a declarator block?", "~";
report "-==5", "Prefix - requires an argument, but no valid term found. Did you mean - to be an opening bracket for a declarator block?", "-";
report "- == 5", "Prefix - requires an argument, but no valid term found. Did you mean - to be an opening bracket for a declarator block?", "-";
report "++=5", "Prefix ++ requires an argument, but no valid term found. Did you mean ++ to be an opening bracket for a declarator block?", "++";
report "-*5", "Two terms in a row", "-*";
report "- , 5", "Prefix - requires an argument, but no valid term found. Did you mean - to be an opening bracket for a declarator block?", "-";

# A range without its end
report "say (..)", "Please use ..* for indefinite range", "say (..";
report "say [..]", "Cannot reduce .. because structural operators are diffy and not chaining", "say ";
report "say (..^)", "Preceding context expects a term, but found infix ..^ instead.", "say (..^";
report "say ..", "Preceding context expects a term, but found infix .. instead.", "say ..";
report "1..;", "Missing required term after infix", "1..";
report "1..^;", "Missing required term after infix", "1..^";
report "say (1..)", "Please use ..* for indefinite range", "say (1..";
report "[..^]", "Cannot reduce ..^ because structural operators are diffy and not chaining", "";
report "f(1..)", "Please use ..* for indefinite range", "f(1..";
report "1 ..", "Missing required term after infix", "1 ..";

# A call without its method
report "say 5 .", "Malformed postfix call (only basic method calls that exclusively use a dot can be detached)", "say 5 .";
report "say 5 .;", "Malformed postfix call (only basic method calls that exclusively use a dot can be detached)", "say 5 .";
report "say (5 .)", "Malformed postfix call (only basic method calls that exclusively use a dot can be detached)", "say (5 .";
report "say *.;", "Malformed postfix call", "say *.";
report "say \$_.", "Malformed postfix call", "say \$_.";
report "say \"a\" . \"b\"", "Unsupported use of . to concatenate strings. In Raku please use: ~.", "say \"a\" .";
report "say 3 * * 4", "Two terms in a row", "say 3 * *";

# Names that no declaration made
report "say \$::x", "Variable '\$x' is not declared. Perhaps you forgot a 'sub' if this was intended to be part of a signature?", "say ";
report "my \$q = \$::y", "Variable '\$y' is not declared. Perhaps you forgot a 'sub' if this was intended to be part of a signature?", "my \$q =";
report "let \$x", "Variable '\$x' is not declared. Perhaps you forgot a 'sub' if this was intended to be part of a signature?", "";
report "let \$x = 5", "Variable '\$x' is not declared. Perhaps you forgot a 'sub' if this was intended to be part of a signature?", "";
report "temp \$x", "Variable '\$x' is not declared. Perhaps you forgot a 'sub' if this was intended to be part of a signature?", "";

# Quotes and lists that are not closed
report "q[abc", "Couldn't find terminator ] (corresponding [ was at line 1)", "q[abc";
report "q[a[b", "Couldn't find terminator ] (corresponding [ was at line 1)", "q[a[b";
report "qq[abc", "Couldn't find terminator ] (corresponding [ was at line 1)", "qq[abc";
report "q<abc", "Couldn't find terminator > (corresponding < was at line 1)", "q<abc";
report "<<a b", "Unable to parse expression in shell-quote words; couldn't find final '>>' (corresponding starter was at line 1)", "<<a b";
report "«a b", "Unable to parse expression in shell-quote words; couldn't find final '»' (corresponding starter was at line 1)", "«a b";
report "qw<a b", "Couldn't find terminator > (corresponding < was at line 1)", "qw<a b";
report "<a b", "Unable to parse expression in quote words; couldn't find final '>' (corresponding starter was at line 1)", "<a b";

# Substitutions
report "\$_='a'; s\{a}", "Missing assignment operator", "\$_='a'; s\{a}";
report "\$_='a'; s\{a}\{b}", "Unsupported use of brackets around replacement. In Raku please use: assignment syntax.", "\$_='a'; s\{a}";
report "\$_='a'; s\{a} \{b}", "Unsupported use of brackets around replacement. In Raku please use: assignment syntax.", "\$_='a'; s\{a}";
report "\$_='a'; s\{a}\{b", "Unsupported use of brackets around replacement. In Raku please use: assignment syntax.", "\$_='a'; s\{a}";
report "\$_='a'; s[a]\{b", "Unsupported use of brackets around replacement. In Raku please use: assignment syntax.", "\$_='a'; s[a]";
report "\$_='a'; s[a] b", "Missing assignment operator", "\$_='a'; s[a]";
report "\$_='a'; s<a><b", "Unsupported use of brackets around replacement. In Raku please use: assignment syntax.", "\$_='a'; s<a>";
report "\$_='a'; s\{a}\{b}g", "Unsupported use of brackets around replacement. In Raku please use: assignment syntax.", "\$_='a'; s\{a}";

# Regexes that are not closed
report "/abc", "Unable to parse regex; couldn't find final '/'", "/abc";
report "say /abc", "Unable to parse regex; couldn't find final '/'", "say /abc";
report "m/abc", "Couldn't find terminator / (corresponding / was at line 1)", "m/abc";
report "rx/abc", "Couldn't find terminator / (corresponding / was at line 1)", "rx/abc";
report "m\{abc", "Couldn't find terminator } (corresponding \{ was at line 1)", "m\{abc";
report "rx\{abc", "Couldn't find terminator } (corresponding \{ was at line 1)", "rx\{abc";
report "m<abc", "Couldn't find terminator > (corresponding < was at line 1)", "m<abc";
report "s/abc", "Couldn't find terminator /", "s/abc";
report "s\{abc", "Couldn't find terminator }", "s\{abc";
report "tr/abc", "Couldn't find terminator /", "tr/abc";
report "/a\\/", "Unable to parse regex; couldn't find final '/'", "/a\\/";
report "/<a/", "Unable to parse expression in metachar:sym<assert>; couldn't find final '>' (corresponding starter was at line 1)", "/<a";
report "/<a b/", "Unable to parse expression in metachar:sym<assert>; couldn't find final '>' (corresponding starter was at line 1)", "/<a b";
report "/<a>b", "Unable to parse regex; couldn't find final '/'", "/<a>b";
report "/<.a/", "Unable to parse expression in metachar:sym<assert>; couldn't find final '>' (corresponding starter was at line 1)", "/<.a";
report "/<:a/", "Unable to parse expression in metachar:sym<assert>; couldn't find final '>' (corresponding starter was at line 1)", "/<:a";
report "/<-[a]/", "Unable to parse expression in metachar:sym<assert>; couldn't find final '>' (corresponding starter was at line 1)", "/<-[a]";
report "/<\$x/", "Unable to parse expression in metachar:sym<assert>; couldn't find final '>' (corresponding starter was at line 1)", "/<\$x";
report "/<!a/", "Unable to parse expression in metachar:sym<assert>; couldn't find final '>' (corresponding starter was at line 1)", "/<!a";
report "/<?a/", "Unable to parse expression in metachar:sym<assert>; couldn't find final '>' (corresponding starter was at line 1)", "/<?a";
report "/<\&a/", "Unable to parse expression in metachar:sym<assert>; couldn't find final '>' (corresponding starter was at line 1)", "/<\&a";
report "/<a=b/", "Unable to parse expression in metachar:sym<assert>; couldn't find final '>' (corresponding starter was at line 1)", "/<a=b";
report "/<a.b/", "Unable to parse expression in metachar:sym<assert>; couldn't find final '>' (corresponding starter was at line 1)", "/<a";
report "/<a><b/", "Unable to parse expression in metachar:sym<assert>; couldn't find final '>' (corresponding starter was at line 1)", "/<a><b";
report "/<a>+ <b/", "Unable to parse expression in metachar:sym<assert>; couldn't find final '>' (corresponding starter was at line 1)", "/<a>+ <b";
report "/[<a]/", "Unable to parse expression in metachar:sym<assert>; couldn't find final '>' (corresponding starter was at line 1)", "/[<a";
report "/(<a)/", "Unable to parse expression in metachar:sym<assert>; couldn't find final '>' (corresponding starter was at line 1)", "/(<a";
report "m/<a/", "Unable to parse expression in metachar:sym<assert>; couldn't find final '>' (corresponding starter was at line 1)", "m/<a";
report "rx\{<a}", "Unable to parse expression in metachar:sym<assert>; couldn't find final '>' (corresponding starter was at line 1)", "rx\{<a";
report "m\{<a b}", "Unable to parse expression in metachar:sym<assert>; couldn't find final '>' (corresponding starter was at line 1)", "m\{<a b";
report "/ab'c/", "Unable to parse expression in single quotes; couldn't find final \"'\" (corresponding starter was at line 1)", "/ab'c/";
report "/ab\"c/", "Unable to parse expression in double quotes; couldn't find final '\"' (corresponding starter was at line 1)", "/ab\"c/";

# An attribute that no class is around is refused before the program runs.
sub refused(Str $code, Str $message, Str $pre) {
    my $run = run $*EXECUTABLE, '-e', $code, :out, :err;
    my $out = $run.out.slurp(:close);
    my $err = $run.err.slurp(:close).subst(/\e '[' \d* m/, '', :g);
    subtest $code.raku, {
        plan 3;
        is $out, '', 'nothing runs';
        ok $err.contains($message), 'message' or diag $err;
        ok $err.contains("{$pre}<HERE>"), 'place' or diag $err;
    }
}

my $nowhere = "here; maybe you'd like a class or a role?";
refused 'say 1; has $.x', "You cannot declare attribute '\$.x' $nowhere", 'say 1; has ';
refused 'say 1; has $x', "You cannot declare attribute '\$!x' $nowhere", 'say 1; has ';
refused 'sub f { has $.x }; say 1', "You cannot declare attribute '\$.x' $nowhere", 'sub f { has ';
refused 'say 1; if 0 { has $.y }', "You cannot declare attribute '\$.y' $nowhere", 'say 1; if 0 { has ';
refused 'module A { has $.x }; say 1', "A module cannot have attributes, but you tried to declare '\$.x'", 'module A { has ';

# A declared name is no keyword, whatever it is spelled like.
{
    my \loop = 3;
    is (loop, 4), (3, 4), 'my \loop';
    is do {loop}, 3, 'my \loop at the end of a block';
}
{
    constant whenever = 5;
    is whenever, 5, 'constant whenever';
}
{
    my (\gather, \do) = 1, 2;
    is (gather, do), (1, 2), 'my (\gather, \do)';
}

done-testing;
