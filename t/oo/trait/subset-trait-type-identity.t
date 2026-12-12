use Test;

plan 18;

my role PathMetadata[:$path] {
    method json-path() { $path }
}

my @trait-types;
my $second-trait-type;
multi trait_mod:<is>(Mu:U $type, :$json-path! --> Nil) {
    @trait-types.push($type);
    $type.HOW does PathMetadata[:path($json-path)];
}
multi trait_mod:<is>(Mu:U $type, :$observe-type! --> Nil) {
    $second-trait-type = $type;
}

my subset Rule of Hash is json-path('$.outer') is observe-type where .<vlan>:exists;
ok @trait-types[0].self =:= Rule, 'the trait receives the lexical subset type';
ok $second-trait-type.self =:= Rule, 'successive traits receive the same type';
is Rule.HOW.?json-path, '$.outer', 'the lexical subset keeps its HOW metadata';
isa-ok { vlan => 10 }, Rule, 'the subset accepts a value satisfying its refinement';
nok {} ~~ Rule, 'the subset rejects a value failing its refinement';
my &outer-rule = -> Rule $value { $value };
my $outer-constraint = &outer-rule.signature.params[0].constraint_list[0];
ok $outer-constraint.self =:= Rule, 'signature reflection returns the lexical subset type';
is $outer-constraint.HOW.?json-path, '$.outer', 'signature constraints retain HOW metadata';

my &escaped-rule;
{
    my subset Rule of Str is json-path('$.inner') where *.chars > 0;
    ok @trait-types[1].self =:= Rule, 'a shadowing declaration passes its own type to the trait';
    is Rule.HOW.?json-path, '$.inner', 'the shadowing type has its own HOW metadata';
    my &inner-rule = -> Rule $value { $value };
    &escaped-rule = -> Rule $value { $value };
    my $inner-constraint = &inner-rule.signature.params[0].constraint_list[0];
    ok $inner-constraint.self =:= Rule, 'the inner signature reflects the shadowing subset';
    is $inner-constraint.HOW.?json-path, '$.inner', 'the inner constraint keeps its own metadata';
}
is Rule.HOW.?json-path, '$.outer', 'the outer type retains its HOW metadata';
my $escaped-constraint = &escaped-rule.signature.params[0].constraint_list[0];
ok $escaped-constraint.self =:= @trait-types[1].self, 'reflection outside the scope keeps the original type';
is $escaped-constraint.HOW.?json-path, '$.inner', 'the escaped constraint retains its HOW metadata';

module SubsetTraitPackage {
    our subset Rule of Str is json-path('$.package') where *.chars > 0;
}
ok @trait-types[2].self =:= SubsetTraitPackage::Rule,
    'the trait receives the package-qualified subset type';
is SubsetTraitPackage::Rule.HOW.?json-path, '$.package', 'the package subset keeps its HOW metadata';
ok 'x' ~~ SubsetTraitPackage::Rule, 'the package subset remains usable by its qualified name';
is @trait-types.elems, 3, 'each declaration applies its trait once';
