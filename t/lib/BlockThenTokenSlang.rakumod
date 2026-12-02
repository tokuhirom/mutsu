# Fixture for t/lang/parsing/slang-block-then-own-token.t (#20026): a slang
# production that calls the core `block` rule and then matches its own text
# right after the closing brace (`repeat-it {} * 2`), as EEL's patterns follow
# a code block with a quantifier (`[ {} ]*`).
use v6.e.PREVIEW;
use nqp;

module BlockThenTokenSlang { }

my role Grammar {
    token statement-control:sym<repeat-it> {
        'repeat-it' <.end-keyword> <.ws> <block> <.ws> '*' <.ws> $<times>=\d+
    }
}

my role Actions {
    method statement-control:sym<repeat-it>(Mu $/) {
        my $block = nqp::atkey($/.hash, 'block').ast;
        my $times = nqp::atkey($/.hash, 'times').Str.Int;
        my $call = RakuAST::Call::Name.new(
            name => RakuAST::Name.from-identifier('run-times'),
            args => RakuAST::ArgList.new(
                $block,
                RakuAST::IntLiteral.new($times),
            ),
        );
        self.attach: $/, RakuAST::Statement::Expression.new(expression => $call);
    }
}

sub run-times(&block, $times) is export { block() for ^$times; $times }

sub EXPORT() {
    my $LANG := $*LANG;
    $LANG.define_slang('MAIN',
        $LANG.slang_grammar('MAIN').^mixin(Grammar),
        $LANG.slang_actions('MAIN').^mixin(Actions));
    Map.new('&run-times' => &run-times)
}
