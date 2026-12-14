use v6;
use Test;

# An action runs when its rule reduces, before the next sibling is matched,
# as rakudo does. Two shapes sent a rule down the all-ends path, where the
# actions only ran after the whole parse (TestML's grammar, #22243): a later
# optional call of a rule that contains `<!>`, and a rule that starts with a
# call of a consuming named regex (`<LOWER>` is `regex { <[a..z]> }`).

plan 4;

{
    class S { has @.points }
    my $st;
    my @all;
    grammar G {
        regex ALWAYS { <?> }
        regex NEVER  { <!> }
        token TOP  { [ \s | <stmt> ]* }
        token stmt { <try> <pc>+ <ac>? ';' }
        token try  { <ALWAYS> }
        token pc   { '*' (\w+) }
        token ac   { [ <tac> '=' ] | [ <nac> <NEVER> ] }
        token tac  { <ALWAYS> }
        token nac  { <ALWAYS> }
    }
    class A {
        method try($/)  { $st = S.new }
        method pc($/)   { $st.points.push(~$0) }
        method stmt($/) { @all.push($st) }
    }
    ok G.parse("*a*b;\n*c;\n", :actions(A)), 'parses';
    is @all.map({ .points.join(',') }).join('|'), 'a,b|c',
        'each statement action runs before the next statement starts';
}

{
    # The argument list starts with a named regex, so before the fix the
    # analysis took `<call>` to be able to re-enter itself at its start.
    my @log;
    grammar H {
        regex LOWER { <[a..z]> }
        regex LP    { '(' }
        token TOP   { <call> }
        token call  { <name> [ <LP> <arg> [ ',' <arg> ]* ')' ]? }
        token name  { <LOWER>+ }
        token arg   { <call> | \d+ }
    }
    class B {
        method name($/) { @log.push("name " ~ $/) }
        method arg($/)  { @log.push("arg " ~ $/) }
        method call($/) { @log.push("call " ~ $/) }
    }
    ok H.parse('f(1,g(2),3)', :actions(B)), 'nested calls parse';
    is @log.join('|'),
        'name f|arg 1|name g|arg 2|call g(2)|arg g(2)|arg 3|call f(1,g(2),3)',
        'actions run in reduction order';
}
