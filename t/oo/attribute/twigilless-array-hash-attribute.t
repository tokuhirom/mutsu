use v6;
use Test;

# A twigil-less `has @a` / `has %h` is the attribute `@!a` / `%!h`: a write
# through `@a` in one method reaches the instance, and another method's `@a`
# reads it (#20957, Dependency::Sort).

plan 9;

{
    class D {
        has @Dep; has $x = 3;
        method add($v) { push @Dep, $v }
        method show { (@Dep.end, $x, (0..@Dep.end).map({ @Dep[$_] }).join(",")).join("|") }
    }
    my $d = D.new; $d.add(5); $d.add(6);
    is $d.show, '1|3|5,6', 'push @a in one method is read by another';
}

{
    class E { has @a; method add($v) { @a.push($v) }; method get { @a } }
    my $e = E.new; $e.add(1); $e.add(2);
    is-deeply $e.get.List, (1, 2), '@a.push reaches the attribute';
    my $other = E.new;
    is $other.get.elems, 0, 'each instance has its own array';
}

{
    class G { has @a = 1, 2; method get { @a } }
    is-deeply G.new.get.List, (1, 2), 'an initialized twigil-less array reads in a method';
}

{
    class I { has @a; method set($v) { @a[0] = $v }; method get { @a } ; method viatwigil { @!a } }
    my $i = I.new; $i.set(7);
    is-deeply $i.get.List, (7,), 'an element store through @a reaches the attribute';
    is-deeply $i.viatwigil.List, (7,), '@!a sees the store made through @a';
}

{
    class F { has %h; method add($k) { %h{$k} = 1 }; method get { %h } }
    my $f = F.new; $f.add("a"); $f.add("b");
    is $f.get.keys.sort.join(","), 'a,b', 'a twigil-less hash keeps its stores';
}

{
    class H { has $x; method set { $x = 5 }; method get { $x } }
    my $h = H.new; $h.set;
    is $h.get, 5, 'a twigil-less scalar still aliases its attribute';
}

{
    class J { has @a; method fill { @a = 1, 2, 3 }; method total { [+] @a } }
    my $j = J.new; $j.fill;
    is $j.total, 6, 'list assignment to @a reaches the attribute';
}
