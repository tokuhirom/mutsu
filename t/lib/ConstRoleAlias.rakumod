need ConstRoleAlias::Kernel;
# Re-export the role under a constant, and refer to it from a closure in the
# module's mainline (as the Wheel distribution's subset does).
our constant Shape is export = ConstRoleAlias::Kernel::Shape;
my subset ShapeLike of Mu where { $_ ~~ Shape };
sub is-shape-like($x) is export { $x ~~ ShapeLike }
