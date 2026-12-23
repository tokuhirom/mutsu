use Test;

# What the numeric methods of a type object answer (#23116). The table was
# measured against rakudo 2026.11.

sub answer(&call) {
    my $warned = False;
    my $result = do {
        CONTROL { when CX::Warn { $warned = True; .resume } }
        try call()
    }
    with $! {
        my $m = .message;
        return 'wants:' ~ $1 ~ '.' ~ $0 if $m ~~ /"method '" (<-[']>+) "' must be an object instance of type" \s+ "'" (<-[']>+) "'"/;
        return 'attributes' if $m.contains('Cannot look up attributes');
        return 'unbox' if $m.contains('Cannot unbox a type object');
        return do given .^name {
            when 'X::Numeric::Uninitialized' { 'uninitialized' }
            when 'X::Method::NotFound' { 'no-method' }
            when 'X::Multi::NoMatch' { 'no-match' }
            default { "$_: $m" }
        }
    }
    ($warned ?? 'warns:' !! 'gives:') ~ $result.raku
}

my @table =
    Rat => q[denominator=attributes; numerator=attributes; nude=attributes; norm=gives:Rat; Rat=wants:Rat.Rat; FatRat=wants:Rat.FatRat; Complex=wants:Rational.Num; Num=wants:Rational.Num; succ=attributes; pred=attributes; re=no-method; im=no-method; reals=no-method; isNaN=attributes; rand=uninitialized],
    FatRat => q[denominator=attributes; numerator=attributes; nude=attributes; norm=gives:FatRat; Rat=wants:FatRat.Rat; FatRat=wants:FatRat.FatRat; Complex=wants:Rational.Num; Num=wants:Rational.Num; succ=attributes; pred=attributes; re=no-method; im=no-method; reals=no-method; isNaN=attributes; rand=uninitialized],
    IntStr => q[denominator=no-method; numerator=no-method; nude=no-method; norm=no-method; Rat=wants:Int.Rat; FatRat=wants:Int.FatRat; Complex=wants:Str.Num; Num=wants:Str.Num; succ=wants:Allomorph.succ; pred=wants:Allomorph.pred; re=no-method; im=no-method; reals=no-method; isNaN=gives:Bool::False; rand=uninitialized],
    NumStr => q[denominator=no-method; numerator=no-method; nude=no-method; norm=no-method; Rat=wants:Num.Rat; FatRat=wants:Num.FatRat; Complex=wants:Str.Num; Num=wants:Str.Num; succ=wants:Allomorph.succ; pred=wants:Allomorph.pred; re=no-method; im=no-method; reals=no-method; isNaN=wants:Num.isNaN; rand=wants:Num.rand],
    RatStr => q[denominator=attributes; numerator=attributes; nude=attributes; norm=gives:RatStr; Rat=wants:RatStr.Rat; FatRat=wants:Rat.FatRat; Complex=wants:Str.Num; Num=wants:Str.Num; succ=wants:Allomorph.succ; pred=wants:Allomorph.pred; re=no-method; im=no-method; reals=no-method; isNaN=attributes; rand=uninitialized],
    ComplexStr => q[denominator=no-method; numerator=no-method; nude=no-method; norm=no-method; Rat=no-match; FatRat=no-match; Complex=wants:ComplexStr.Complex; Num=wants:Str.Num; succ=wants:Allomorph.succ; pred=wants:Allomorph.pred; re=attributes; im=attributes; reals=wants:Complex.reals; isNaN=wants:Complex.isNaN; rand=wants:Str.Num],
    UInt => q[denominator=no-method; numerator=no-method; nude=no-method; norm=no-method; Rat=wants:Int.Rat; FatRat=wants:Int.FatRat; Complex=wants:Int.Num; Num=wants:Int.Num; succ=uninitialized; pred=uninitialized; re=no-method; im=no-method; reals=no-method; isNaN=gives:Bool::False; rand=uninitialized],
    Real => q[denominator=no-method; numerator=no-method; nude=no-method; norm=no-method; Rat=wants:Real.Rat; FatRat=wants:Numeric.FatRat; Complex=wants:Real.Num; Num=wants:Real.Num; succ=uninitialized; pred=uninitialized; re=no-method; im=no-method; reals=no-method; isNaN=gives:Bool::False; rand=uninitialized],
    Rational => q[denominator=wants:Mu.denominator; numerator=wants:Mu.numerator; nude=attributes; norm=gives:Rational; Rat=wants:Real.Rat; FatRat=wants:Numeric.FatRat; Complex=wants:Rational.Num; Num=wants:Rational.Num; succ=attributes; pred=attributes; re=no-method; im=no-method; reals=no-method; isNaN=attributes; rand=uninitialized],
    Duration => q[denominator=no-method; numerator=no-method; nude=no-method; norm=no-method; Rat=wants:Duration.Rat; FatRat=wants:Numeric.FatRat; Complex=wants:Duration.Num; Num=wants:Duration.Num; succ=uninitialized; pred=uninitialized; re=no-method; im=no-method; reals=no-method; isNaN=gives:Bool::False; rand=uninitialized],
    Instant => q[denominator=no-method; numerator=no-method; nude=no-method; norm=no-method; Rat=wants:Instant.Rat; FatRat=wants:Numeric.FatRat; Complex=wants:Instant.Num; Num=wants:Instant.Num; succ=uninitialized; pred=uninitialized; re=no-method; im=no-method; reals=no-method; isNaN=gives:Bool::False; rand=uninitialized],
    Int => q[denominator=no-method; numerator=no-method; nude=no-method; norm=no-method; Rat=wants:Int.Rat; FatRat=wants:Int.FatRat; Complex=wants:Int.Num; Num=wants:Int.Num; succ=uninitialized; pred=uninitialized; re=no-method; im=no-method; reals=no-method; isNaN=gives:Bool::False; rand=uninitialized],
    Num => q[denominator=no-method; numerator=no-method; nude=no-method; norm=no-method; Rat=wants:Num.Rat; FatRat=wants:Num.FatRat; Complex=unbox; Num=gives:Num; succ=wants:Num.succ; pred=wants:Num.pred; re=no-method; im=no-method; reals=no-method; isNaN=wants:Num.isNaN; rand=wants:Num.rand],
    Bool => q[denominator=no-method; numerator=no-method; nude=no-method; norm=no-method; Rat=wants:Int.Rat; FatRat=wants:Int.FatRat; Complex=wants:Int.Num; Num=wants:Int.Num; succ=gives:Bool::True; pred=gives:Bool::False; re=no-method; im=no-method; reals=no-method; isNaN=gives:Bool::False; rand=uninitialized],
    Complex => q[denominator=no-method; numerator=no-method; nude=no-method; norm=no-method; Rat=no-match; FatRat=no-match; Complex=gives:Complex; Num=wants:Complex.Num; succ=warns:<1+0i>; pred=warns:<-1+0i>; re=attributes; im=attributes; reals=wants:Complex.reals; isNaN=wants:Complex.isNaN; rand=wants:Complex.Num],
    Str => q[denominator=no-method; numerator=no-method; nude=no-method; norm=no-method; Rat=warns:0.0; FatRat=warns:FatRat.new(0, 1); Complex=warns:<0+0i>; Num=wants:Str.Num; succ=wants:Str.succ; pred=wants:Str.pred; re=no-method; im=no-method; reals=no-method; isNaN=no-method; rand=wants:Str.Num],
    Cool => q[denominator=no-method; numerator=no-method; nude=no-method; norm=no-method; Rat=warns:0.0; FatRat=warns:FatRat.new(0, 1); Complex=warns:<0+0i>; Num=warns:0e0; succ=no-method; pred=no-method; re=no-method; im=no-method; reals=no-method; isNaN=no-method; rand=warns:0e0],
;

plan @table + 45;

for @table {
    my $type = ::(.key);
    my @got = .value.split('; ').map: {
        my $method = .split('=')[0];
        "$method=" ~ answer { $type."$method"() }
    }
    is @got.join('; '), .value, "the numeric methods of the type object {.key}";
}

is answer({ Num.unpolar(1) }), 'uninitialized', 'Num.unpolar';
is answer({ Str.unpolar(1) }), 'warns:<0+0i>', 'Str.unpolar';
is answer({ 1.unpolar(Int) }), 'uninitialized', 'unpolar by an undefined angle';
is answer({ Str.roots(2).elems }), 'warns:2', 'Str.roots';
is answer({ Int.roots(2) }), 'wants:Int.Num', 'Int.roots';
is answer({ Num.roots(2) }), 'unbox', 'Num.roots';
is answer({ Rat.roots(2) }), 'wants:Rational.Num', 'Rat.roots';
is answer({ Complex.roots(2) }), 'wants:Complex.roots', 'Complex.roots';

my \int = Int;
my \any = Any;
my \mu  = Mu;
throws-like { expmod(int, 2, 3) }, X::AdHoc, message => /'big integer operations on concrete objects'/, 'expmod of an undefined base';
throws-like { expmod(2, int, 3) }, X::AdHoc, message => /'big integer operations on concrete objects'/, 'expmod to an undefined power';
is answer({ lsb(any) }), 'no-match', 'lsb(Any)';
is answer({ msb(int) }), 'no-match', 'msb(Int)';
is answer({ sum(mu) }), 'no-match', 'sum(Mu)';
is answer({ .Complex }), 'warns:<0+0i>', "{.^name}.Complex warns" for Array, Hash, Range, Match;

# `cmp` compares an undefined operand as "", with a warning.
is answer({ Int cmp 1 }), 'warns:Order::Less', 'Int cmp 1';
is answer({ 1 cmp Int }), 'warns:Order::More', '1 cmp Int';
is answer({ Int cmp Str }), 'warns:Order::Same', 'Int cmp Str';
is answer({ Str cmp "" }), 'warns:Order::Same', 'Str cmp ""';
is answer({ Int cmp Int }), 'gives:Order::Same', 'Int cmp Int';
is answer({ Nil cmp 1 }), 'warns:Order::Less', 'Nil cmp 1';
is answer({ Int cmp Inf }), 'gives:Order::Less', 'Int cmp Inf';
is answer({ Int cmp -Inf }), 'gives:Order::More', 'Int cmp -Inf';
is answer({ Int cmp NaN }), 'warns:Order::Less', 'Int cmp NaN';
is answer({ Int cmp () }), 'warns:Order::Same', 'Int cmp ()';
is answer({ Int cmp (1..2) }), 'wants:Int.Num', 'Int cmp a Range';
is answer({ 1i cmp Int }), 'wants:Int.Num', 'a Complex cmp Int';
is answer({ Str cmp 1i }), 'warns:Order::Less', 'Str cmp a Complex';
is answer({ mu cmp 1 }), 'no-match', 'Mu cmp 1';
is answer({ Num before 1 }), 'warns:Bool::True', 'Num before 1';
is answer({ Int before Str }), 'warns:Bool::False', 'Int before Str';
is answer({ Int after 1 }), 'warns:Bool::False', 'Int after 1';
is answer({ Int coll 1 }), 'no-match', 'Int coll 1';
is answer({ Int unicmp 1 }), 'no-match', 'Int unicmp 1';
is answer({ (Str, Int).sort.map(*.^name).join(' ') }), 'warns:"Str Int"', 'undefined elements sort as equal';
is answer({ (Int, "").sort.map(*.^name).join(' ') }), 'warns:"Int Str"', 'and as ""';
is answer({ (3, Int, 1).sort.map(*.defined).join(' ') }), 'warns:"False True True"', 'ahead of a number';
is answer({ (-Inf, Int, 1).sort.map(*.defined).join(' ') }), 'warns:"True False True"', 'but behind -Inf';
is answer({ (mu, 1).sort.List }), 'no-match', 'a Mu does not sort';
is answer({ max(1, Int) }), 'gives:1', 'max skips an undefined value';
is answer({ (1, Int, 2).minmax }), 'gives:1..2', 'and so does minmax';
is answer({ class Point is Int { }; Point.succ }), 'uninitialized', 'a subclass of Int';
throws-like 'my @a = [cmp] 1, 2', X::Syntax::CannotMeta, message => /'Cannot reduce cmp because structural operators are diffy'/, 'a cmp reduction';
