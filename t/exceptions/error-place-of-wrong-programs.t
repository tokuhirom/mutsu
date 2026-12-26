use Test;

# What a compile error says and where it points: the excerpt in front of the
# marker is compared, in addition to the message.

sub report(Str $code, Str $message, Str $pre) {
    use MONKEY-SEE-NO-EVAL;
    my $error;
    { EVAL $code; CATCH { default { $error = $_ } } }
    subtest $code.raku, {
        plan 2;
        is ($error.?message // '').words.join(' '), $message, 'message';
        is ($error.?pre // '').subst('<BOL>', ''), $pre, 'place';
    }
}

# A block that is never closed

# One CATCH and one CONTROL per block
report "say 1; CATCH \{ }; CATCH \{ }", "Only one CATCH block is allowed", "";
report "sub f \{ say 1; CATCH \{ }; CATCH \{ } }", "Only one CATCH block is allowed", "sub f \{ ";
report "if 1 \{ CONTROL \{ }; say 5; CONTROL \{ } }", "Only one CONTROL block is allowed", "if 1 \{ ";
report "\{ CATCH \{ CATCH \{ }; CATCH \{ } } }", "Only one CATCH block is allowed", "\{ CATCH \{ ";

# One `unit` declaration, ahead of any other package
report "unit class A; unit class B;", "Too late for unit-scoped class definition; Please use the block form.", "unit class A; unit class B;";
report "unit module A; unit class B; say 5;", "Too late for unit-scoped class definition; Please use the block form.", "unit module A; unit class B;";
report "unit module A; class B \{ }; unit class C; say 5;", "Too late for unit-scoped class definition; Please use the block form.", "nit module A; class B \{ }; unit class C;";
report "unit class A2 is Int; unit class B2 is Str; 5", "Too late for unit-scoped class definition; Please use the block form.", "t class A2 is Int; unit class B2 is Str;";
report "unit class A4; \{ unit class B4; }", "Too late for unit-scoped class definition; Please use the block form.", "unit class A4; \{ unit class B4; ";
report "class A6 \{ unit class B6; say 3 }", "Too late for unit-scoped class definition; Please use the block form.", "class A6 \{ unit class B6;";
report "unit class A; unit sub MAIN;", "Too late for unit-scoped sub definition; Please use the block form.", "unit class A; unit sub MAIN;";
report "unit module A; unit sub MAIN(\$x); say 5;", "Too late for unit-scoped sub definition; Please use the block form.", "unit module A; unit sub MAIN(\$x);";
report "class A \{ }; sub MAIN; say 3", "Too late for unit-scoped sub definition; Please use the block form.", "class A \{ }; sub MAIN;";
report "class A3 \{ unit sub MAIN; }", "Too late for unit-scoped sub definition; Please use the block form.", "class A3 \{ unit sub MAIN;";
report "unit sub MAIN; unit class A5;", "Too late for unit-scoped class definition; Please use the block form.", "unit sub MAIN; unit class A5;";

# Keywords with nothing after them
report "do", "Whitespace required after keyword 'do'", "do";
report "do ;", "Missing block or statement", "do";
report "do;", "Whitespace required after keyword 'do'", "do";
report "say (do )", "Missing block or statement", "say (do ";
report "say (do)", "Whitespace required after keyword 'do'", "say (do";
report "\{ do }", "Missing block or statement", "\{ do ";
report "my \$x = try ;", "Missing block or statement", "my \$x = try";
report "gather", "Whitespace required after keyword 'gather'", "gather";
report "gather;", "Whitespace required after keyword 'gather'", "gather";
report "start ;", "Missing block or statement", "start";
report "once ;", "Missing block or statement", "once";
report "react", "Whitespace required after keyword 'react'", "react";
report "supply ;", "Missing block or statement", "supply";
report "quietly ;", "Missing block or statement", "quietly";
report "sink ;", "Missing block or statement", "sink";
report "eager ;", "Missing block or statement", "eager";
report "lazy ;", "Missing block or statement", "lazy";
report "hyper ;", "Missing block or statement", "hyper";
report "race ;", "Missing block or statement", "race";
report "BEGIN", "Whitespace required after keyword 'BEGIN'", "BEGIN";
report "BEGIN ;", "Missing block or statement", "BEGIN";
report "LEAVE ;", "Missing block or statement", "LEAVE";
report "FIRST;", "Whitespace required after keyword 'FIRST'", "FIRST";
report "END ;", "Missing block or statement", "END";
report "loop", "Whitespace required after keyword 'loop'", "loop";
report "loop ;", "Missing block", "loop";
report "loop;", "Whitespace required after keyword 'loop'", "loop";
report "repeat ;", "Missing block", "repeat";

# Two modifiers of one kind in parentheses
report "(1 if 1 if 1)", "Missing semicolon", "(1 if 1 ";
report "(1 for 1..5 if 1)", "Missing semicolon", "(1 for 1..5 ";

# A routine whose name starts with an underscore
report "_1", "Undeclared routine: _1 used at line 1", "";
report "say _a", "Undeclared routine: _a used at line 1", "";

# An infix, or a regex, where a term belongs
report "..1", "Preceding context expects a term, but found infix .. instead.", "..";
report "say 1, ..5", "Preceding context expects a term, but found infix .. instead.", "say 1, ..";
report "say == 3", "Preceding context expects a term, but found infix == instead.", "say ==";
report "say 1 + == 3", "Preceding context expects a term, but found infix == instead.", "say 1 + ==";
report "(1, , 3)", "Preceding context expects a term, but found infix , instead.", "(1, ,";
report "(=> 3)", "Preceding context expects a term, but found infix => instead.", "(=>";
report "~~ 5", "Expected a term, but found either infix ~~ or redundant prefix ~ (to suppress this message, please use a space like ~ ~)", "~~";
report "?? 1 !! 2", "Expected a term, but found either infix ?? or redundant prefix ? (to suppress this message, please use a space like ? ?)", "??";
report "say ^..5", "Prefix ^ requires an argument, but no valid term found. Did you mean ^ to be an opening bracket for a declarator block?", "say ^";
report "say // 1", "Null regex not allowed. Please use .comb if you wanted to produce a sequence of characters from a string.", "say //";
report "say 1 + // 2", "Null regex not allowed. Please use .comb if you wanted to produce a sequence of characters from a string.", "say 1 + //";

# A number with a word glued to it
report "say 0xg", "Confused", "";
report "say 1e", "Confused", "";
report "say 5a", "Confused", "";
report "say 0x", "Confused", "";

# Empty branches of a regex
report "/a||||b/", "Null regex not allowed. Please use .comb if you wanted to produce a sequence of characters from a string.", "/a|||";
report "/||||a/", "Null regex not allowed. Please use .comb if you wanted to produce a sequence of characters from a string.", "/|||";
report "/a|||||b/", "Null regex not allowed. Please use .comb if you wanted to produce a sequence of characters from a string.", "/a|||";
report "/a||/", "Null regex not allowed. Please use .comb if you wanted to produce a sequence of characters from a string.", "/a||";
report "/a||  ||b/", "Null regex not allowed. Please use .comb if you wanted to produce a sequence of characters from a string.", "/a||  |";
report "/(a||||b)/", "Null regex not allowed. Please use .comb if you wanted to produce a sequence of characters from a string.", "/(a|||";
report "/[|| || a]/", "Null regex not allowed. Please use .comb if you wanted to produce a sequence of characters from a string.", "/[|| |";
report "/a \&\& || b/", "Null regex not allowed. Please use .comb if you wanted to produce a sequence of characters from a string.", "/a \&\& |";
report "/[<[z..b]>]/", "Illegal reversed character range", "/[<[";
report "/<[a..c z .. b]>/", "Illegal reversed character range", "/<[a..c ";

# Escapes in a string
report "\"a\\xg\"", "Unrecognized backslash sequence: '\\x'", "\"a\\";
report "\"a \\w b\"", "Unrecognized backslash sequence: '\\w'", "\"a \\";
report "\"\\1\"", "Unrecognized backslash sequence: '\\1'. Did you mean \$0?", "\"\\";
report "\"\\c[a, nosuch]\"", "Unrecognized character name [a]", "\"\\c[a";
report "\"\\c[]\"", "Unrecognized \\c character", "\"\\c";
report "\"\\x[41,zz]\"", "Unable to parse expression in hex character; couldn't find final ']' (corresponding starter was at line 1)", "\"\\x[41";
report "\"\\x[12\"", "Unable to parse expression in hex character; couldn't find final ']' (corresponding starter was at line 1)", "\"\\x[12";
report "\"\\o[9]\"", "'9' is not a valid number", "\"\\o[9";
report "\"a \{\"\\x\"} b\"", "Unrecognized backslash sequence: '\\x'", "\"a \{\"\\";
report "qq\{a \\x}", "Unrecognized backslash sequence: '\\x'", "qq\{a \\";
report "q:b\{a \\x}", "Unrecognized backslash sequence: '\\x'", "q:b\{a \\";

# Adverbs, replacements, quoted names
report "qq:nosuch/a/", "Unrecognized adverb: :nosuch", "qq";
report "qw:nosuch/x/", "Unrecognized adverb: :nosuch", "qw";
report "qq:q/x/", "Too late for :q", "qq";
report "\"a\" ~~ m:i:nosuch/a/", "Adverb nosuch not allowed on m", "\"a\" ~~ ";
report "\"a\" ~~ rx:g/a/", "Adverb g not allowed on rx", "\"a\" ~~ ";
report "f(:!a<1>)", "Argument not allowed on negated pair with key 'a'", "f(:!a<";
report ":!a(5)", "Argument not allowed on negated pair with key 'a'", ":!a(";
report "say \"a\".'b' ; 5", "Quoted method name requires parenthesized arguments. If you meant to concatenate two strings, use '~'.", "say \"a\".'b'";
report "\"\$*CWD.'uc'\"", "Quoted method name requires parenthesized arguments. If you meant to concatenate two strings, use '~'.", "\"\$*CWD.'uc'";

# Signatures
report "sub f(\$x! = 5) \{ }", "Cannot put default on required parameter \$x", "sub f(";
report "sub f(\$x, *\@a = 5) \{ }", "Cannot put default on slurpy parameter a", "sub f(\$x, ";
report "sub f(*\%h = 5) \{ }", "Cannot put default on slurpy parameter h", "sub f(";
report "sub f(\$x: \$y) \{ }", "Can only use the : invocant marker in the signature for a method", "sub f(\$x: \$y";
report "-> \$x: \{ }", "Can only use the : invocant marker in the signature for a method", "-> \$x:";

# Traits and placeholders
report "sub f(\$x, \$y is nosuch) \{ }", "Can't use unknown trait 'is' -> 'nosuch' in a parameter declaration.", "sub f(\$x, ";
report "my \@a is nosuch;", "Can't use unknown trait 'is' -> 'nosuch' in variable declaration.", "my ";
report "say \$^a", "Cannot use placeholder parameter \$^a outside of a sub or block", "say ";
report "sub f(\$x) \{ \$^a }", "Placeholder variable '\$^a' cannot override existing signature", "sub f(\$x) \{ ";

# Look-alikes that are fine
{
    use MONKEY-SEE-NO-EVAL;
    is (EVAL 'unit module Wrong::M { our $x = 5 }; $Wrong::M::x'), 5, 'unit module with a block';
    is (EVAL 'unit class Wrong::C { method f { 5 } }; Wrong::C.f'), 5, 'unit class with a block';
    is (EVAL 'unit role Wrong::R { method f { 5 } }; Wrong::R.f'), 5, 'unit role with a block';
    is (EVAL 'class Wrong::A { }; unit class Wrong::B { }; Wrong::B.^name'), 'Wrong::B',
        'unit class with a block after another class';
    is (EVAL 'class Wrong::D { unit class E { } }; Wrong::D::E.^name'), 'Wrong::D::E',
        'unit class with a block in a class';
    is (EVAL 'unit class Wrong::F:ver<1.{2}> { }; Wrong::F.^name'), 'Wrong::F',
        'a brace in an adverb is no block';
    is-deeply (EVAL "[,]\n").elems, 0, 'a reduction of nothing at the end of the code';
    is (EVAL 'sub gather { 7 }; gather;'), 7, 'a declared sub named gather';
    is (EVAL 'sub postfix:<min>($x) { $x * 60 }; 5min'), 300, 'a declared postfix after a number';
    is (EVAL 'sub _a { 8 }; _a'), 8, 'a declared sub named _a';
}
is (do => 1).key, 'do', 'a pair with the key do';
is ("ab" ~~ /ab &&& a./).Str, 'ab', '&& and an opening &';
is ("ab" ~~ /ab && & a./).Str, 'ab', '&& and an opening & after a blank';
is ("b" ~~ /a ||| b/).Str, 'b', '|| and an opening |';

done-testing;
