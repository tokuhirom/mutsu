# A repository class composed in its own compunit, which gets the
# CompUnit::Repository::Locally prelude (t/modules/compunit/
# compunit-repository-locally-installable-roles.t, #21780).
unit module LocallyRepoFixture;
class FixtureRepo does CompUnit::Repository does CompUnit::Repository::Locally is export {
    method short-id { 'fixture' }
    method need(|) { die 'not here' }
    method loaded { () }
}
