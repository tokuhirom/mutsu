# `use lib "CLASS#opt(v)#PATH"` and `repository-for-spec` build a repository
# class the program defines (#21942).
use Test;
plan 6;
class CompUnit::Repository::Mine does CompUnit::Repository {
    has $.prefix;
    has $.name;
    method need(|) { die "no" }
    method loaded() { () }
    method id() { 'mine' }
    method short-id() { 'mine' }
}
use lib 'CompUnit::Repository::Mine#name(site)#/tmp/mine-repo';
is $*REPO.^name, 'CompUnit::Repository::Mine', 'a class-naming spec puts an instance of CLASS at the head';
is $*REPO.prefix, '/tmp/mine-repo', 'its prefix is the path';
is $*REPO.name, 'site', 'an option becomes a named argument';
ok $*REPO.next-repo ~~ CompUnit::Repository, 'the old head follows it';
my $r = CompUnit::RepositoryRegistry.repository-for-spec('CompUnit::Repository::Mine#/tmp/other');
isa-ok $r, CompUnit::Repository::Mine, 'repository-for-spec builds the class';
is $r.prefix, '/tmp/other', 'with the path as its prefix';
