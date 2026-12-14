our $Mutsu::Slang::Host::G;
our $Mutsu::Slang::Host::Built;
our $Mutsu::Slang::Host::A;
our $Mutsu::Slang::Host::Roles;
# `$*ORIGIN-SOURCE` of a statement override: the unit the statement is in.
class Mutsu::Slang::Host::OriginSource { has $.original-file }
sub mutsu-slang-host-run(Str $rule, Str $source, @groles, @aroles, :$node, :$block, Int :$pos = 0, Int :$to, :$file, :$compose-only, Mu :$package, :$parse-scope) {
    # The composed grammar is a type object, which is never `.defined`: key the
    # cache on the roles it was composed from, so it is built once per slang
    # registration rather than once per production. Only the compose-only call
    # asks: the host makes it whenever the roles differ from the last ones it
    # composed, so a production finds them composed.
    if $compose-only {
        my $roles = (|@groles, '|', |@aroles).map(*.WHICH).join(' ');
        unless $Mutsu::Slang::Host::A.defined && $Mutsu::Slang::Host::Roles eq $roles {
            $Mutsu::Slang::Host::Roles = $roles;
            my $g = Metamodel::GrammarHOW.new_type(:name<Raku::Grammar>);
            $g.^add_parent(Mutsu::Slang::Host::Base);
            $g.^add_role($_) for @groles;
            $g.^compose;
            my $a = Metamodel::ClassHOW.new_type(:name<Raku::Actions>);
            $a.^add_parent(Mutsu::Slang::Host::Actions);
            $a.^add_role($_) for @aroles;
            $a.^compose;
            $Mutsu::Slang::Host::G = $g;
            $Mutsu::Slang::Host::A = $a.new;
        }
        return;
    }
    if $node.defined {
        # A numeric literal's `$/` is the text it was written as, holding the
        # capture the core grammar's `numish` has (`integer`, `decimal-number`,
        # `radix-number`), which an override reads by key.
        my %hash;
        if $rule eq 'numish' && $source.chars {
            my $part = Match.new(:orig($source), :from(0), :to($source.chars));
            # Only an ASCII integer, decimal or radix literal has a capture; `NaN`,
            # `Inf`, `∞`, a unum (`Ⅼ`, `⅔`), `<1/2>` and `<1+2i>` are numish alone.
            my $key = $source.starts-with(':') ?? 'radix-number'
                !! $source ~~ /^ [ 0 <[xXoObB]> <[0..9a..fA..F_]>+ | <[0..9]> <[0..9_]>* ] $/ ?? 'integer'
                !! $source ~~ /^ <[0..9.]> <[0..9_.eE+\-]>* $/ ?? 'decimal-number'
                !! Nil;
            %hash{$key} = $part if $key;
        }
        # A statement's `$/` is the statement within its unit's text (`.from`,
        # `.to` and `.orig` place it); other overrides see their own text.
        my $core = Match.new(:orig($source), :from($pos), :to($to // $source.chars), :hash(%hash));
        $core.make($node);
        my $*ORIGIN-SOURCE = Mutsu::Slang::Host::OriginSource.new(:original-file($file // ''));
        # A statement the parser offers as it commits it: `$*R` answers the
        # parser's open scopes, and a lexical the action merges is declared in
        # the innermost one (ADR-21813 §2.2, §2.3).
        if $parse-scope {
            my $*R = Mutsu::Slang::Host::Resolver.new(:known, :$package, :global(GLOBAL), :parse-scope);
            my $*CU = Mutsu::Slang::Host::CompUnit.new;
            $Mutsu::Slang::Host::A."$rule"($core);
            return ($core.to, $core.ast);
        }
        $Mutsu::Slang::Host::A."$rule"($core);
        return ($core.to, $core.ast);
    }
    # The host runs in the unit's own interpreter: its resolver answers the
    # package the production stands in and GLOBAL, the real ones (ADR-19903).
    my $*R = Mutsu::Slang::Host::Resolver.new(:known, :$package, :global(GLOBAL));
    my $*CU = Mutsu::Slang::Host::CompUnit.new;
    $Mutsu::Slang::Host::Built = Nil;
    # rakudo's `variable-declarator` tries `sigilless-variable` with
    # `$*IN-DECL` set to 'variable' (Slang::Nogil reads it).
    my $*IN-DECL = $rule eq 'sigilless-variable' ?? 'variable' !! '';
    # A wrapped statement list runs in the scope rakudo's `<block>` / `method-def`
    # entered for it: the routine whose body it is, else a bare block (ADR-16888 §2.6).
    # A method name outside an interpolating string: `$*QSIGIL` is empty.
    my $*QSIGIL = '';
    my $m = $rule eq 'statementlist'
        ?? do {
            my $*BLOCK = $block // RakuAST::Block.new;
            $Mutsu::Slang::Host::G.subparse($source, :rule($rule), :$pos, :actions($Mutsu::Slang::Host::A))
        }
        # rakudo's `dotty` passes `methodop` the dotty it stands after; the
        # host's answer is only where the method op ends, which it does not change.
        !! $rule eq 'methodop'
        ?? $Mutsu::Slang::Host::G.subparse($source, :rule($rule), :$pos, :args(\(Nil)), :actions($Mutsu::Slang::Host::A))
        !! $Mutsu::Slang::Host::G.subparse($source, :rule($rule), :$pos, :actions($Mutsu::Slang::Host::A));
    return Nil unless $m;
    # A lexeme token: where its match ends is the whole answer.
    return ($m.to, Nil) if $rule eq any(<sigilless-variable pointy-block-starter identifier name methodop>, 'term:sym<identifier>');
    # A node the core action built for a production the slang's own token matched
    # (a `for` with the slang's extra clause) stands for it: a slang action that
    # only `callsame`s into the core one, or that attached nothing, leaves it.
    # (A shim leaves the last core production's node on the cursor, so `.ast`
    # alone cannot tell.)
    if !$Mutsu::Slang::Host::Built.defined && !$m.ast.defined && Mutsu::Slang::Host::Actions.can($rule) {
        Mutsu::Slang::Host::Actions.new."$rule"($m);
    }
    if $Mutsu::Slang::Host::Built.defined {
        return ($m.to, $Mutsu::Slang::Host::Built);
    }
    # Constants the production installed become `my constant NAME = VALUE`
    # declarations of the unit, standing for the statement.
    if $*R.generated.elems && $m.ast.defined {
        # The production ran in the unit's interpreter, so what it minted (a
        # type) is the unit's already and travels as it is.
        my @decls = $*R.generated.map: -> $d {
            my sub literal($value) {
                RakuAST::Term::Declaration.new(RakuAST::Declaration::ResolvedConstant.new(:compile-time-value($value)))
            }
            my $init := literal($d.value);
            RakuAST::Statement::Expression.new(expression => RakuAST::VarDeclaration::Constant.new(
                name => $d.name,
                initializer => RakuAST::Initializer::Assign.new($init)))
        };
        # TODO: a production installing several constants needs a statement
        # group the hook can lower; none exists, so it is refused rather than
        # dropping all but one.
        die "slang production installed {@decls.elems} generated lexicals; only one is supported" if @decls.elems > 1;
        my $stmt := @decls.head;
        return ($m.to, RakuAST::StatementList.new($stmt));
    }
    # A package declarator that parsed its own body (ADR-17741). Its action
    # bound into the unit's own packages (ADR-19903, ADR-19959): the lexicals
    # it declared are the values it imported, as rakudo binds them at parse
    # time, the last import of a name winning (`:force`).
    if $m.ast.defined && $rule.split(':')[0] eq any(<package-declarator package_declarator>) {
        my sub literal($value) {
            RakuAST::Term::Declaration.new(RakuAST::Declaration::ResolvedConstant.new(:compile-time-value($value)))
        }
        my %last = $*R.imports.map({ .key => .value });
        my @lexicals = $*R.imports.map(*.key).unique.map: -> $name {
            RakuAST::Statement::Expression.new(expression => RakuAST::VarDeclaration::Term.new(
                name => RakuAST::Name.from-identifier($name),
                initializer => RakuAST::Initializer::Bind.new(literal(%last{$name}))))
        };
        # The declaration node itself has nothing left to do at run time: the
        # action bound the package already.
        return ($m.to, @lexicals ?? RakuAST::StatementList.new(|@lexicals) !! $m.ast);
    }
    return ($m.to, $m.ast) if $m.ast.defined;
    # A production whose slang attached no node stands for the core definition it
    # read (rakudo's own `routine-declarator` action answers it): `Slang::Mosdef`
    # has no actions role at all.
    for <routine-def method-def package-def> -> $key {
        my $part = $m.hash{$key};
        return ($m.to, $part.ast) if $part.defined && $part.ast.defined;
    }
    ($m.to, $m.ast)
}
&mutsu-slang-host-run
