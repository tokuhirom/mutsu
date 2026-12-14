use Test;

plan 4;

# A `handles` word list that interpolates a constant delegates the method the
# constant names (#21992).
constant SUFFIX = "bg";

class Target { method bg { "B" }; method fg { "F" } }

class WithQuoted { has $.a handles<<"{SUFFIX}">> }
is WithQuoted.new(a => Target.new).bg, 'B', 'handles«"{CONST}"»';

class WithBlock { has $.a handles<<{SUFFIX}>> }
is WithBlock.new(a => Target.new).bg, 'B', 'handles«{CONST}»';

class WithMixed { has $.a handles<<fg "{SUFFIX}">> }
is WithMixed.new(a => Target.new).fg ~ WithMixed.new(a => Target.new).bg, 'FB',
    'a plain word beside an interpolated constant';

say "# mainline runs before the next declaration";
class AfterMainline { has $.a handles<<"{SUFFIX}">> }
is AfterMainline.new(a => Target.new).bg, 'B',
    'a declaration after mainline code (registered ahead of it)';
