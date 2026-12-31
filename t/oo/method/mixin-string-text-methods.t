use Test;
use MONKEY-SEE-NO-EVAL;

# Cool's text methods read a string mixed into the value
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 199;

sub shows(Str $code, Str $expected) {
    my $got = '';
    {
        my $*OUT = class {
            method print(*@a) { $got ~= @a.join; True }
            method say(*@a) { $got ~= @a.map(*.gist).join ~ "\n"; True }
            method flush { True }
        }
        try EVAL $code;
        $got ~= 'ERR ' ~ $!.message.lines[0] if $!;
    }
    is $got, $expected, $code.trim;
}

shows Q«say (3 but 'three').chars»,
    "5\n";
shows Q«say (3 but 'three').uc»,
    "THREE\n";
shows Q«say (3 but 'three').lc»,
    "three\n";
shows Q«say (3 but 'three').tc»,
    "Three\n";
shows Q«say (3 but 'three').tclc»,
    "Three\n";
shows Q«say (3 but 'three').fc»,
    "three\n";
shows Q«say (3 but 'three').wordcase»,
    "Three\n";
shows Q«say (3 but 'three').flip»,
    "eerht\n";
shows Q«say (3 but 'three').trim»,
    "three\n";
shows Q«say (3 but 'three').trim-leading»,
    "three\n";
shows Q«say (3 but 'three').trim-trailing»,
    "three\n";
shows Q«say (3 but 'three').ord»,
    "116\n";
shows Q«say (3 but 'three').ords»,
    "(116 104 114 101 101)\n";
shows Q«say (3 but 'three').chomp»,
    "three\n";
shows Q«say (3 but 'three').chop»,
    "thre\n";
shows Q«say (3 but 'three').codes»,
    "5\n";
shows Q«say (3 but 'three').words»,
    "(three)\n";
shows Q«say (3 but 'three').lines»,
    "(three)\n";
shows Q«say (3 but 'three').comb»,
    "(t h r e e)\n";
shows Q«say (3 but 'three').NFC»,
    "NFC:0x<0074 0068 0072 0065 0065>\n";
shows Q«say (3 but 'three').succ»,
    "4\n";
shows Q«say (3 but 'three').pred»,
    "2\n";
shows Q«say (3 but 'three').abs»,
    "3\n";
shows Q«say (3 but 'three').Int»,
    "three\n";
shows Q«say (3 but 'three').fmt»,
    "three\n";
shows Q«say (3 but 'three').floor»,
    "three\n";
shows Q«say (3 but 'three').ceiling»,
    "three\n";
shows Q«say (3 but 'three').round»,
    "three\n";
shows Q«say (3 but 'three').truncate»,
    "three\n";
shows Q«say (3 but 'three').samecase('A')»,
    "THREE\n";
shows Q«say (3 but 'three').univals»,
    "(NaN NaN NaN NaN NaN)\n";
shows Q«say (3 but 'three').indent(2)»,
    "  three\n";
shows Q«say (3 but 'three').encode»,
    "utf8:0x<74 68 72 65 65>\n";
shows Q«say (3 but 'three').lines(1)»,
    "(three)\n";
shows Q«say (3 but 'three').path»,
    "\"three\".IO\n";
shows Q«say (True but 'yes').chars»,
    "3\n";
shows Q«say (True but 'yes').uc»,
    "YES\n";
shows Q«say (True but 'yes').flip»,
    "sey\n";
shows Q«say (2.5 but 'two').uc»,
    "TWO\n";
shows Q«say (2.5 but 'two').flip»,
    "owt\n";
shows Q«say (2e0 but 'tw').chars»,
    "2\n";
shows Q«say (2e0 but 'tw').uc»,
    "TW\n";
shows Q«say (2e0 but 'tw').flip»,
    "wt\n";
shows Q«say ('abc' but 'de').substr(1)»,
    "bc\n";
shows Q«say ('abc' but 'de').contains('a')»,
    "True\n";
shows Q«say ((1,2) but 'li').chars»,
    "2\n";
shows Q«say ((1,2) but 'li').uc»,
    "LI\n";
shows Q«say ((1,2) but 'li').flip»,
    "il\n";
shows Q«say ((1..3) but 'ra').chars»,
    "2\n";
shows Q«say ((1..3) but 'ra').uc»,
    "RA\n";
shows Q«say ((1..3) but 'ra').flip»,
    "ar\n";
shows Q«say ([1,2] but 'ar').chars»,
    "2\n";
shows Q«say ([1,2] but 'ar').uc»,
    "AR\n";
shows Q«say ([1,2] but 'ar').flip»,
    "ra\n";
shows Q«say ({a=>1} but 'ha').chars»,
    "2\n";
shows Q«say ({a=>1} but 'ha').uc»,
    "HA\n";
shows Q«say ({a=>1} but 'ha').flip»,
    "ah\n";
shows Q«my role Q {}; say ((3) but Q).floor.^name»,
    "Int+\{Q}\n";
shows Q«my role Q {}; say ((3) but Q).ceiling.^name»,
    "Int+\{Q}\n";
shows Q«my role Q {}; say ((3) but Q).truncate.^name»,
    "Int+\{Q}\n";
shows Q«my role Q {}; say ((3) but Q).round.^name»,
    "Int+\{Q}\n";
shows Q«my role Q {}; say ((3) but Q).narrow.^name»,
    "Int+\{Q}\n";
shows Q«my role Q {}; say ((3) but Q).conj.^name»,
    "Int+\{Q}\n";
shows Q«my role Q {}; say ((-3) but Q).floor.^name»,
    "Int+\{Q}\n";
shows Q«my role Q {}; say ((-3) but Q).ceiling.^name»,
    "Int+\{Q}\n";
shows Q«my role Q {}; say ((-3) but Q).truncate.^name»,
    "Int+\{Q}\n";
shows Q«my role Q {}; say ((-3) but Q).round.^name»,
    "Int+\{Q}\n";
shows Q«my role Q {}; say ((-3) but Q).narrow.^name»,
    "Int+\{Q}\n";
shows Q«my role Q {}; say ((-3) but Q).conj.^name»,
    "Int+\{Q}\n";
shows Q«my role Q {}; say ((2.5) but Q).abs.^name»,
    "Rat+\{Q}\n";
shows Q«my role Q {}; say ((2.5) but Q).succ.^name»,
    "Rat+\{Q}\n";
shows Q«my role Q {}; say ((2.5) but Q).pred.^name»,
    "Rat+\{Q}\n";
shows Q«my role Q {}; say ((2.5) but Q).narrow.^name»,
    "Rat+\{Q}\n";
shows Q«my role Q {}; say ((2.5) but Q).conj.^name»,
    "Rat+\{Q}\n";
shows Q«my role Q {}; say ((2.5) but Q).norm.^name»,
    "Rat+\{Q}\n";
shows Q«my role Q {}; say ((-2.5) but Q).abs.^name»,
    "Rat+\{Q}\n";
shows Q«my role Q {}; say ((-2.5) but Q).succ.^name»,
    "Rat+\{Q}\n";
shows Q«my role Q {}; say ((-2.5) but Q).pred.^name»,
    "Rat+\{Q}\n";
shows Q«my role Q {}; say ((-2.5) but Q).narrow.^name»,
    "Rat+\{Q}\n";
shows Q«my role Q {}; say ((-2.5) but Q).conj.^name»,
    "Rat+\{Q}\n";
shows Q«my role Q {}; say ((-2.5) but Q).norm.^name»,
    "Rat+\{Q}\n";
shows Q«my role Q {}; say ((3.0) but Q).abs.^name»,
    "Rat+\{Q}\n";
shows Q«my role Q {}; say ((3.0) but Q).succ.^name»,
    "Rat+\{Q}\n";
shows Q«my role Q {}; say ((3.0) but Q).pred.^name»,
    "Rat+\{Q}\n";
shows Q«my role Q {}; say ((3.0) but Q).conj.^name»,
    "Rat+\{Q}\n";
shows Q«my role Q {}; say ((3.0) but Q).norm.^name»,
    "Rat+\{Q}\n";
shows Q«my role Q {}; say ((2e0) but Q).conj.^name»,
    "Num+\{Q}\n";
shows Q«my role Q {}; say ((-2e0) but Q).conj.^name»,
    "Num+\{Q}\n";
shows Q«my role Q {}; say ((True) but Q).floor.^name»,
    "Bool+\{Q}\n";
shows Q«my role Q {}; say ((True) but Q).ceiling.^name»,
    "Bool+\{Q}\n";
shows Q«my role Q {}; say ((True) but Q).truncate.^name»,
    "Bool+\{Q}\n";
shows Q«my role Q {}; say ((True) but Q).round.^name»,
    "Bool+\{Q}\n";
shows Q«my role Q {}; say ((True) but Q).narrow.^name»,
    "Bool+\{Q}\n";
shows Q«my role Q {}; say ((True) but Q).conj.^name»,
    "Bool+\{Q}\n";
shows Q«say ((1,2) but 'l i').uc»,
    "L I\n";
shows Q«say ((1,2) but 'l i').lc»,
    "l i\n";
shows Q«say ((1,2) but 'l i').tc»,
    "L i\n";
shows Q«say ((1,2) but 'l i').tclc»,
    "L i\n";
shows Q«say ((1,2) but 'l i').fc»,
    "l i\n";
shows Q«say ((1,2) but 'l i').flip»,
    "i l\n";
shows Q«say ((1,2) but 'l i').trim»,
    "l i\n";
shows Q«say ((1,2) but 'l i').trim-leading»,
    "l i\n";
shows Q«say ((1,2) but 'l i').ord»,
    "108\n";
shows Q«say ((1,2) but 'l i').ords»,
    "(108 32 105)\n";
shows Q«say ((1,2) but 'l i').chomp»,
    "l i\n";
shows Q«say ((1,2) but 'l i').chop»,
    "l \n";
shows Q«say ((1,2) but 'l i').words»,
    "(l i)\n";
shows Q«say ((1,2) but 'l i').lines»,
    "(l i)\n";
shows Q«say ((1,2) but 'l i').comb»,
    "(l   i)\n";
shows Q«say ((1,2) but 'l i').NFC»,
    "NFC:0x<006c 0020 0069>\n";
shows Q«say ((1,2) but 'l i').samecase('A')»,
    "L I\n";
shows Q«say ((1,2) but 'l i').uniname»,
    "LATIN SMALL LETTER L\n";
shows Q«say ((1,2) but 'l i').univals»,
    "(NaN NaN NaN)\n";
shows Q«say ((1,2) but 'l i').indent(2)»,
    "  l i\n";
shows Q«say ((1,2) but 'l i').encode»,
    "utf8:0x<6C 20 69>\n";
shows Q«say ((1,2) but 'l i').path»,
    "\"l i\".IO\n";
shows Q«say ((1,2) but 'l i').Version»,
    "vl.i\n";
shows Q«say ({a=>1} but 'h a').uc»,
    "H A\n";
shows Q«say ({a=>1} but 'h a').lc»,
    "h a\n";
shows Q«say ({a=>1} but 'h a').tc»,
    "H a\n";
shows Q«say ({a=>1} but 'h a').tclc»,
    "H a\n";
shows Q«say ({a=>1} but 'h a').fc»,
    "h a\n";
shows Q«say ({a=>1} but 'h a').flip»,
    "a h\n";
shows Q«say ({a=>1} but 'h a').trim»,
    "h a\n";
shows Q«say ({a=>1} but 'h a').trim-leading»,
    "h a\n";
shows Q«say ({a=>1} but 'h a').ord»,
    "104\n";
shows Q«say ({a=>1} but 'h a').ords»,
    "(104 32 97)\n";
shows Q«say ({a=>1} but 'h a').chomp»,
    "h a\n";
shows Q«say ({a=>1} but 'h a').chop»,
    "h \n";
shows Q«say ({a=>1} but 'h a').words»,
    "(h a)\n";
shows Q«say ({a=>1} but 'h a').lines»,
    "(h a)\n";
shows Q«say ({a=>1} but 'h a').comb»,
    "(h   a)\n";
shows Q«say ({a=>1} but 'h a').NFC»,
    "NFC:0x<0068 0020 0061>\n";
shows Q«say ({a=>1} but 'h a').samecase('A')»,
    "H A\n";
shows Q«say ({a=>1} but 'h a').uniname»,
    "LATIN SMALL LETTER H\n";
shows Q«say ({a=>1} but 'h a').univals»,
    "(NaN NaN NaN)\n";
shows Q«say ({a=>1} but 'h a').indent(2)»,
    "  h a\n";
shows Q«say ({a=>1} but 'h a').encode»,
    "utf8:0x<68 20 61>\n";
shows Q«say ({a=>1} but 'h a').path»,
    "\"h a\".IO\n";
shows Q«say ({a=>1} but 'h a').Version»,
    "vh.a\n";
shows Q«say ((1..3) but 'r a').chars»,
    "3\n";
shows Q«say ((1..3) but 'r a').uc»,
    "R A\n";
shows Q«say ((1..3) but 'r a').lc»,
    "r a\n";
shows Q«say ((1..3) but 'r a').tc»,
    "R a\n";
shows Q«say ((1..3) but 'r a').tclc»,
    "R a\n";
shows Q«say ((1..3) but 'r a').fc»,
    "r a\n";
shows Q«say ((1..3) but 'r a').flip»,
    "a r\n";
shows Q«say ((1..3) but 'r a').trim»,
    "r a\n";
shows Q«say ((1..3) but 'r a').trim-leading»,
    "r a\n";
shows Q«say ((1..3) but 'r a').ord»,
    "114\n";
shows Q«say ((1..3) but 'r a').ords»,
    "(114 32 97)\n";
shows Q«say ((1..3) but 'r a').chomp»,
    "r a\n";
shows Q«say ((1..3) but 'r a').chop»,
    "r \n";
shows Q«say ((1..3) but 'r a').codes»,
    "3\n";
shows Q«say ((1..3) but 'r a').words»,
    "(r a)\n";
shows Q«say ((1..3) but 'r a').lines»,
    "(r a)\n";
shows Q«say ((1..3) but 'r a').comb»,
    "(r   a)\n";
shows Q«say ((1..3) but 'r a').NFC»,
    "NFC:0x<0072 0020 0061>\n";
shows Q«say ((1..3) but 'r a').samecase('A')»,
    "R A\n";
shows Q«say ((1..3) but 'r a').uniname»,
    "LATIN SMALL LETTER R\n";
shows Q«say ((1..3) but 'r a').univals»,
    "(NaN NaN NaN)\n";
shows Q«say ((1..3) but 'r a').indent(2)»,
    "  r a\n";
shows Q«say ((1..3) but 'r a').encode»,
    "utf8:0x<72 20 61>\n";
shows Q«say ((1..3) but 'r a').path»,
    "\"r a\".IO\n";
shows Q«say ((1..3) but 'r a').Version»,
    "vr.a\n";
shows Q«say ('ab' but 'c d').wordcase»,
    "Ab\n";
shows Q«say ('ab' but 'c d').fmt('%s')»,
    "ab\n";
shows Q«say ('ab' but 'c d').split('a')»,
    "( b)\n";
shows Q«say ('ab' but 'c d').subst('a','z')»,
    "zb\n";
shows Q«say ('ab' but 'c d').trans('a'=>'z')»,
    "zb\n";
shows Q«say ('ab' but 'c d').match(/a/)»,
    "｢a｣\n";
shows Q«say ('ab' but 'c d').index('a')»,
    "0\n";
shows Q«say ('ab' but 'c d').indices('a')»,
    "(0)\n";
shows Q«say ('ab' but 'c d').IO»,
    "\"ab\".IO\n";
shows Q«say ('ab' but 'c d').comb(/a/)»,
    "(a)\n";
shows Q«say ('ab' but 'c d').substr-eq('a',0)»,
    "True\n";
shows Q«say ('ab' but 'c d').contains('a')»,
    "True\n";
shows Q«say (3 but role { method Str { 'ab' } }).univals»,
    "(NaN NaN)\n";
shows Q«say (3 but role { method Str { 'ab' } }).path»,
    "\"ab\".IO\n";
shows Q«say (3 but role { method Str { 'ab' } }).Version»,
    "vab\n";
shows Q«say (3 but 'ab').Version»,
    "vab\n";
shows Q«say (3 but 'ab').uniprops»,
    "(Ll Ll)\n";
shows Q«say (3 but 'ab').uninames»,
    "(LATIN SMALL LETTER A LATIN SMALL LETTER B)\n";
shows Q«say ((1,2) but 'ab').uninames»,
    "(LATIN SMALL LETTER A LATIN SMALL LETTER B)\n";
shows Q«say ((1,2) but 'ab').uniprop»,
    "Ll\n";
shows Q«say ((1,2) but 'ab').uniprops»,
    "(Ll Ll)\n";
shows Q«say ('ab' but 'c d').rindex('c')»,
    "Nil\n";
shows Q«say ('ab' but 'c d').starts-with('a')»,
    "True\n";
shows Q«say ('ab' but 'c d').ends-with('d')»,
    "False\n";
shows Q«say (True but 'ye s').words»,
    "(ye s)\n";
shows Q«say (True but 'ye s').fmt»,
    "ye s\n";
shows Q«say (True but 'ye s').ord»,
    "121\n";
shows Q«say (True but 'ye s').path»,
    "\"ye s\".IO\n";
shows Q«say (True but role { method Str { 'ab' } }).uc»,
    "AB\n";
shows Q«say ((1,2) but role { method Str { 'ab' } }).uc»,
    "AB\n";
shows Q«say ((1,2) but role { method Str { 'ab' } }).split('a')»,
    "( b)\n";
shows Q«say (-2.5 but 'two').abs»,
    "two\n";
shows Q«say (2.5 but 'two').succ»,
    "two\n";
shows Q«say (2.5 but 'two').narrow»,
    "two\n";
