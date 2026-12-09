use Test;

# ADR-11276 §9.241: assigning to `Attribute.get_value`, a repository's
# `next-repo`, `Variable.var` and `IO::Path`'s read-only `SPEC`/`CWD` runs the
# lvalue row of the owner Rakudo declares the method on.

plan 12;

{
    class P { has $!secret = 1; method secret { $!secret } }
    my $p = P.new;
    my $attr = P.^attributes.first(*.name eq '$!secret');
    $attr.get_value($p) = 42;
    is $p.secret, 42, 'Attribute.get_value($obj) = $v stores into the object';
    my $m = 'get_value';
    $attr."$m"($p) = 7;
    is $p.secret, 7, 'a dynamic get_value name reaches the same row';
}

{
    class Q { has $.x is rw = 0 }
    class R is Q { }
    my $r = R.new;
    my $attr = Q.^attributes.first(*.name eq '$!x');
    $attr.get_value($r) = 'set';
    is $r.x, 'set', 'get_value stores into an instance of a subclass';
}

{
    my $a = CompUnit::Repository::FileSystem.new(:prefix<lib>);
    my $b = CompUnit::Repository::FileSystem.new(:prefix<t>);
    $a.next-repo = $b;
    is $a.next-repo.prefix.basename, "t", 'next-repo = assigns the link (FileSystem)';
}

{
    class MyRepo is CompUnit::Repository::FileSystem { }
    my $a = MyRepo.new(:prefix<lib>);
    my $b = CompUnit::Repository::FileSystem.new(:prefix<t>);
    $a.next-repo = $b;
    is $a.next-repo.prefix.basename, "t", 'next-repo = assigns the link on a subclass';
}

{
    multi trait_mod:<is>(Variable $v, :$seeded!) { $v.var = $seeded }
    my $x is seeded(5);
    is $x, 5, 'Variable.var = assigns the variable from a trait handler';
}

{
    role Tagged { has $.tag = 't' }
    multi trait_mod:<is>(Variable $v, :$mixed-seed!) {
        $v does Tagged;
        $v.var = $mixed-seed;
    }
    my $y is mixed-seed(9);
    is $y, 9, 'Variable.var = works on a Variable with a role mixed in';
}

{
    my $p = '.'.IO;
    throws-like { $p.SPEC = 5 }, X::Assignment::RO, 'IO::Path.SPEC is read-only';
    throws-like { $p.CWD = 5 }, X::Assignment::RO, 'IO::Path.CWD is read-only';
    my $m = 'SPEC';
    throws-like { $p."$m"() = 5 }, X::Assignment::RO, 'a dynamic SPEC name is read-only too';
}

{
    class Holder { has IO::Path $.p is rw }
    my $h = Holder.new(p => '.'.IO);
    throws-like { $h.p.SPEC = 5 }, X::Assignment::RO,
        'SPEC through an rw attribute is read-only';
}

{
    class MyPath is IO::Path { has $.CWD is rw }
    my $mp = MyPath.new('.');
    $mp.CWD = '/x';
    is $mp.CWD, '/x', 'a subclass that declares its own rw CWD keeps it';
}
