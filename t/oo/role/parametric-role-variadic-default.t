use Test;

# Reduced from Acme::Cow6's punned constructor.
role Options[$name = 'default', |options] {
    has $.name;
    has $.enabled = False;
    method new(*%overrides) {
        self.bless(:$name, |options, |%overrides)
    }
    method role-options { options }
}

is Options.new.name, 'default', 'the pun keeps the positional default';
ok Options.new(:enabled).enabled, 'an empty role capture contributes no arguments';
is Options.new.role-options.elems, 0, 'the defaulted capture has no positionals';
is Options['explicit', :enabled].new.name, 'explicit', 'explicit role arguments still bind';
ok Options['explicit', :enabled].new.enabled, 'a supplied role capture forwards its named argument';

role VariadicOnly[|args] { method argc { args.elems } }
is VariadicOnly.new.argc, 0, 'a capture alone permits a default pun';

role PositionalsOnly[*@args] { method argc { @args.elems } }
role NamedOnly[*%args] { method argc { %args.elems } }
is PositionalsOnly.new.argc, 0, 'a positional slurpy receives an empty array';
is NamedOnly.new.argc, 0, 'a named slurpy receives an empty hash';

done-testing;
