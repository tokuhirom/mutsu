# A compunit that names CompUnit::Repository::Locally only as a type
# constraint, so it gets no role prelude (#21780).
unit module LocallyConstraintFixture;
sub takes-locally(CompUnit::Repository::Locally $repo) is export { $repo.path-spec }
sub builtin-is-locally() is export { $*REPO ~~ CompUnit::Repository::Locally }
