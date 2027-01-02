use Test;

# A variable of one name declared around a role, in the role's body and in the
# class that does the role: a method, and a block, `gather` or `start` in it,
# means the nearest one around where it is written.

plan 68;

my $v0 = 1;
    role In0 { method s { $v0++; 1 };
    method sh { $v0.raku } };
    class Ch0 does In0 { my $v0 = 50;
    method cs { 1 };
    method csh { $v0.raku } };
    Ch0.s; Ch0.cs;
    Ch0.s; Ch0.cs;
    is "{Ch0.csh} {Ch0.sh} {$v0.raku}", '50 3 3', 'shape 1';

my $v1 = 1;
    role In1 { method s { (start { $v1++ }).result; 1 };
    method sh { $v1.raku } };
    class Ch1 does In1 { my $v1 = 50;
    method cs { 1 };
    method csh { $v1.raku } };
    Ch1.s; Ch1.cs;
    Ch1.s; Ch1.cs;
    is "{Ch1.csh} {Ch1.sh} {$v1.raku}", '50 3 3', 'shape 2';

module Mm2 { my $v2 = 1;
    role In2 { method s { (1,2).map({$v2 += $_}).eager; 1 };
    method sh { $v2.raku } };
    class Ch2 does In2 { my $v2 = 50;
    method cs { 1 };
    method csh { $v2.raku } };
    our sub run { Ch2.s; Ch2.cs;
    Ch2.s; Ch2.cs;
    is "{Ch2.csh} {Ch2.sh} {$v2.raku}", '50 7 7', 'shape 3'; } }; Mm2::run;

module Mm3 { my $v3 = 1;
    role In3 { my $v3 = 30;
    method s { (1,2).map({$v3 += $_}).eager; 1 };
    method sh { $v3.raku } };
    class Ch3 does In3 { our $v3 = 50;
    method cs { 1 };
    method csh { $v3.raku } };
    our sub run { Ch3.s; Ch3.cs;
    Ch3.s; Ch3.cs;
    is "{Ch3.csh} {Ch3.sh} {$v3.raku}", '50 36 1', 'shape 4'; } }; Mm3::run;

our $v4 = 1;
    role In4 { method s { $v4 = 7; 1 };
    method sh { $v4.raku } };
    class Ch4 does In4 { my $v4 = 50;
    method cs { 1 };
    method csh { $v4.raku } };
    Ch4.s; Ch4.cs;
    Ch4.s; Ch4.cs;
    is "{Ch4.csh} {Ch4.sh} {$v4.raku}", '50 7 7', 'shape 5';

module Mm5 { our $v5 = 1;
    role In5 { method s { $v5++; 1 };
    method sh { $v5.raku } };
    class Ch5 does In5 { my $v5 = 50;
    method cs { 1 };
    method csh { $v5.raku } };
    our sub run { Ch5.s; Ch5.cs;
    Ch5.s; Ch5.cs;
    is "{Ch5.csh} {Ch5.sh} {$v5.raku}", '50 3 3', 'shape 6'; } }; Mm5::run;

module Mm6 { our $v6 = 1;
    role In6 { method s { (gather { $v6 = 9; take 1 }).eager; 1 };
    method sh { $v6.raku } };
    class Ch6 does In6 { my $v6 = 50;
    method cs { 1 };
    method csh { $v6.raku } };
    our sub run { Ch6.s; Ch6.cs;
    Ch6.s; Ch6.cs;
    is "{Ch6.csh} {Ch6.sh} {$v6.raku}", '50 9 9', 'shape 7'; } }; Mm6::run;

module Mm7 { our $v7 = 1;
    role In7 { my $v7 = 30;
    method s { $v7 = 7; 1 };
    method sh { $v7.raku } };
    class Ch7 does In7 { my $v7 = 50;
    method cs { 1 };
    method csh { $v7.raku } };
    our sub run { Ch7.s; Ch7.cs;
    Ch7.s; Ch7.cs;
    is "{Ch7.csh} {Ch7.sh} {$v7.raku}", '50 7 1', 'shape 8'; } }; Mm7::run;

module Mm8 { our $v8 = 1;
    role In8 { my $v8 = 30;
    method s { (start { $v8++ }).result; 1 };
    method sh { $v8.raku } };
    class Ch8 does In8 { my $v8 = 50;
    method cs { 1 };
    method csh { $v8.raku } };
    our sub run { Ch8.s; Ch8.cs;
    Ch8.s; Ch8.cs;
    is "{Ch8.csh} {Ch8.sh} {$v8.raku}", '50 32 1', 'shape 9'; } }; Mm8::run;

module Mm9 { our $v9 = 1;
    role In9 { my $v9 = 30;
    method s { 1 };
    method sh { $v9.raku } };
    class Ch9 does In9 { my $v9 = 50;
    method cs { (1,2).map({$v9 += $_}).eager; 1 };
    method csh { $v9.raku } };
    our sub run { Ch9.s; Ch9.cs;
    Ch9.s; Ch9.cs;
    is "{Ch9.csh} {Ch9.sh} {$v9.raku}", '56 30 1', 'shape 10'; } }; Mm9::run;

module Mm10 { our $v10 = 1;
    role In10 { method s { (1,2).map({$v10 += $_}).eager; 1 };
    method sh { $v10.raku } };
    class Ch10 does In10 { our $v10 = 50;
    method cs { 1 };
    method csh { $v10.raku } };
    our sub run { Ch10.s; Ch10.cs;
    Ch10.s; Ch10.cs;
    is "{Ch10.csh} {Ch10.sh} {$v10.raku}", '50 7 7', 'shape 11'; } }; Mm10::run;

our $v11 = 1;
    role In11 { my $v11 = 30;
    method s { $v11 = 7; 1 };
    method sh { $v11.raku } };
    class Ch11 does In11 { our $v11 = 50;
    method cs { 1 };
    method csh { $v11.raku } };
    Ch11.s; Ch11.cs;
    Ch11.s; Ch11.cs;
    is "{Ch11.csh} {Ch11.sh} {$v11.raku}", '50 7 1', 'shape 12';

our $v12 = 1;
    role In12 { my $v12 = 30;
    method s { (start { $v12++ }).result; 1 };
    method sh { $v12.raku } };
    class Ch12 does In12 { our $v12 = 50;
    method cs { 1 };
    method csh { $v12.raku } };
    Ch12.s; Ch12.cs;
    Ch12.s; Ch12.cs;
    is "{Ch12.csh} {Ch12.sh} {$v12.raku}", '50 32 1', 'shape 13';

our $v13 = 1;
    role In13 { my $v13 = 30;
    method s { 1 };
    method sh { $v13.raku } };
    class Ch13 does In13 { our $v13 = 50;
    method cs { (1,2).map({$v13 += $_}).eager; 1 };
    method csh { $v13.raku } };
    Ch13.s; Ch13.cs;
    Ch13.s; Ch13.cs;
    is "{Ch13.csh} {Ch13.sh} {$v13.raku}", '56 30 1', 'shape 14';

module Mm14 { our $v14 = 1;
    role In14 { my $v14 = 30;
    method s { $v14++; 1 };
    method sh { $v14.raku } };
    class Ch14 does In14 { our $v14 = 50;
    method cs { 1 };
    method csh { $v14.raku } };
    our sub run { Ch14.s; Ch14.cs;
    Ch14.s; Ch14.cs;
    is "{Ch14.csh} {Ch14.sh} {$v14.raku}", '50 32 1', 'shape 15'; } }; Mm14::run;

module Mm15 { our $v15 = 1;
    role In15 { my $v15 = 30;
    method s { (gather { $v15 = 9; take 1 }).eager; 1 };
    method sh { $v15.raku } };
    class Ch15 does In15 { our $v15 = 50;
    method cs { 1 };
    method csh { $v15.raku } };
    our sub run { Ch15.s; Ch15.cs;
    Ch15.s; Ch15.cs;
    is "{Ch15.csh} {Ch15.sh} {$v15.raku}", '50 9 1', 'shape 16'; } }; Mm15::run;

module Mm16 { our $v16 = 1;
    role In16 { my $v16 = 30;
    method s { 1 };
    method sh { $v16.raku } };
    class Ch16 does In16 { our $v16 = 50;
    method cs { $v16 = 7; 1 };
    method csh { $v16.raku } };
    our sub run { Ch16.s; Ch16.cs;
    Ch16.s; Ch16.cs;
    is "{Ch16.csh} {Ch16.sh} {$v16.raku}", '7 30 1', 'shape 17'; } }; Mm16::run;

module Mm17 { our $v17 = 1;
    role In17 { my $v17 = 30;
    method s { 1 };
    method sh { $v17.raku } };
    class Ch17 does In17 { our $v17 = 50;
    method cs { (start { $v17++ }).result; 1 };
    method csh { $v17.raku } };
    our sub run { Ch17.s; Ch17.cs;
    Ch17.s; Ch17.cs;
    is "{Ch17.csh} {Ch17.sh} {$v17.raku}", '52 30 1', 'shape 18'; } }; Mm17::run;

my @v18 = 1, 2;
    role In18 { method s { @v18 = 5,6; 1 };
    method sh { @v18.raku } };
    class Ch18 does In18 { my @v18 = 50, 51;
    method cs { 1 };
    method csh { @v18.raku } };
    Ch18.s; Ch18.cs;
    Ch18.s; Ch18.cs;
    is "{Ch18.csh} {Ch18.sh} {@v18.raku}", '[50, 51] [5, 6] [5, 6]', 'shape 19';

my @v19 = 1, 2;
    role In19 { method s { (start { @v19.push(3) }).result; 1 };
    method sh { @v19.raku } };
    class Ch19 does In19 { my @v19 = 50, 51;
    method cs { 1 };
    method csh { @v19.raku } };
    Ch19.s; Ch19.cs;
    Ch19.s; Ch19.cs;
    is "{Ch19.csh} {Ch19.sh} {@v19.raku}", '[50, 51] [1, 2, 3, 3] [1, 2, 3, 3]', 'shape 20';

module Mm20 { my @v20 = 1, 2;
    role In20 { method s { @v20[0] = 9; 1 };
    method sh { @v20.raku } };
    class Ch20 does In20 { my @v20 = 50, 51;
    method cs { 1 };
    method csh { @v20.raku } };
    our sub run { Ch20.s; Ch20.cs;
    Ch20.s; Ch20.cs;
    is "{Ch20.csh} {Ch20.sh} {@v20.raku}", '[50, 51] [9, 2] [9, 2]', 'shape 21'; } }; Mm20::run;

module Mm21 { my @v21 = 1, 2;
    role In21 { method s { (gather { @v21[0] = 9; take 1 }).eager; 1 };
    method sh { @v21.raku } };
    class Ch21 does In21 { my @v21 = 50, 51;
    method cs { 1 };
    method csh { @v21.raku } };
    our sub run { Ch21.s; Ch21.cs;
    Ch21.s; Ch21.cs;
    is "{Ch21.csh} {Ch21.sh} {@v21.raku}", '[50, 51] [9, 2] [9, 2]', 'shape 22'; } }; Mm21::run;

my @v22 = 1, 2;
    role In22 { method s { 1 };
    method sh { @v22.raku } };
    class Ch22 does In22 { our @v22 = 50, 51;
    method cs { (gather { @v22[0] = 9; take 1 }).eager; 1 };
    method csh { @v22.raku } };
    Ch22.s; Ch22.cs;
    Ch22.s; Ch22.cs;
    is "{Ch22.csh} {Ch22.sh} {@v22.raku}", '[9, 51] [1, 2] [1, 2]', 'shape 23';

my @v23 = 1, 2;
    role In23 { my @v23 = 30, 31;
    method s { (1,2).map({@v23.push($_)}).eager; 1 };
    method sh { @v23.raku } };
    class Ch23 does In23 { our @v23 = 50, 51;
    method cs { 1 };
    method csh { @v23.raku } };
    Ch23.s; Ch23.cs;
    Ch23.s; Ch23.cs;
    is "{Ch23.csh} {Ch23.sh} {@v23.raku}", '[50, 51] [30, 31, 1, 2, 1, 2] [1, 2]', 'shape 24';

my @v24 = 1, 2;
    role In24 { my @v24 = 30, 31;
    method s { 1 };
    method sh { @v24.raku } };
    class Ch24 does In24 { our @v24 = 50, 51;
    method cs { @v24[0]++; 1 };
    method csh { @v24.raku } };
    Ch24.s; Ch24.cs;
    Ch24.s; Ch24.cs;
    is "{Ch24.csh} {Ch24.sh} {@v24.raku}", '[52, 51] [30, 31] [1, 2]', 'shape 25';

module Mm25 { my @v25 = 1, 2;
    role In25 { my @v25 = 30, 31;
    method s { 1 };
    method sh { @v25.raku } };
    class Ch25 does In25 { our @v25 = 50, 51;
    method cs { @v25[0]++; 1 };
    method csh { @v25.raku } };
    our sub run { Ch25.s; Ch25.cs;
    Ch25.s; Ch25.cs;
    is "{Ch25.csh} {Ch25.sh} {@v25.raku}", '[52, 51] [30, 31] [1, 2]', 'shape 26'; } }; Mm25::run;

our @v26 = 1, 2;
    role In26 { method s { @v26 = 5,6; 1 };
    method sh { @v26.raku } };
    class Ch26 does In26 { my @v26 = 50, 51;
    method cs { 1 };
    method csh { @v26.raku } };
    Ch26.s; Ch26.cs;
    Ch26.s; Ch26.cs;
    is "{Ch26.csh} {Ch26.sh} {@v26.raku}", '[50, 51] [5, 6] [5, 6]', 'shape 27';

our @v27 = 1, 2;
    role In27 { method s { (start { @v27.push(3) }).result; 1 };
    method sh { @v27.raku } };
    class Ch27 does In27 { my @v27 = 50, 51;
    method cs { 1 };
    method csh { @v27.raku } };
    Ch27.s; Ch27.cs;
    Ch27.s; Ch27.cs;
    is "{Ch27.csh} {Ch27.sh} {@v27.raku}", '[50, 51] [1, 2, 3, 3] [1, 2, 3, 3]', 'shape 28';

module Mm28 { our @v28 = 1, 2;
    role In28 { method s { @v28[0] = 9; 1 };
    method sh { @v28.raku } };
    class Ch28 does In28 { my @v28 = 50, 51;
    method cs { 1 };
    method csh { @v28.raku } };
    our sub run { Ch28.s; Ch28.cs;
    Ch28.s; Ch28.cs;
    is "{Ch28.csh} {Ch28.sh} {@v28.raku}", '[50, 51] [9, 2] [9, 2]', 'shape 29'; } }; Mm28::run;

module Mm29 { our @v29 = 1, 2;
    role In29 { method s { (gather { @v29[0] = 9; take 1 }).eager; 1 };
    method sh { @v29.raku } };
    class Ch29 does In29 { my @v29 = 50, 51;
    method cs { 1 };
    method csh { @v29.raku } };
    our sub run { Ch29.s; Ch29.cs;
    Ch29.s; Ch29.cs;
    is "{Ch29.csh} {Ch29.sh} {@v29.raku}", '[50, 51] [9, 2] [9, 2]', 'shape 30'; } }; Mm29::run;

module Mm30 { our @v30 = 1, 2;
    role In30 { my @v30 = 30, 31;
    method s { @v30.push(4); 1 };
    method sh { @v30.raku } };
    class Ch30 does In30 { my @v30 = 50, 51;
    method cs { 1 };
    method csh { @v30.raku } };
    our sub run { Ch30.s; Ch30.cs;
    Ch30.s; Ch30.cs;
    is "{Ch30.csh} {Ch30.sh} {@v30.raku}", '[50, 51] [30, 31, 4, 4] [1, 2]', 'shape 31'; } }; Mm30::run;

module Mm31 { our @v31 = 1, 2;
    role In31 { my @v31 = 30, 31;
    method s { (gather { @v31[0] = 9; take 1 }).eager; 1 };
    method sh { @v31.raku } };
    class Ch31 does In31 { my @v31 = 50, 51;
    method cs { 1 };
    method csh { @v31.raku } };
    our sub run { Ch31.s; Ch31.cs;
    Ch31.s; Ch31.cs;
    is "{Ch31.csh} {Ch31.sh} {@v31.raku}", '[50, 51] [9, 31] [1, 2]', 'shape 32'; } }; Mm31::run;

module Mm32 { our @v32 = 1, 2;
    role In32 { my @v32 = 30, 31;
    method s { 1 };
    method sh { @v32.raku } };
    class Ch32 does In32 { my @v32 = 50, 51;
    method cs { @v32.push(4); 1 };
    method csh { @v32.raku } };
    our sub run { Ch32.s; Ch32.cs;
    Ch32.s; Ch32.cs;
    is "{Ch32.csh} {Ch32.sh} {@v32.raku}", '[50, 51, 4, 4] [30, 31] [1, 2]', 'shape 33'; } }; Mm32::run;

module Mm33 { our @v33 = 1, 2;
    role In33 { my @v33 = 30, 31;
    method s { 1 };
    method sh { @v33.raku } };
    class Ch33 does In33 { my @v33 = 50, 51;
    method cs { (1,2).map({@v33.push($_)}).eager; 1 };
    method csh { @v33.raku } };
    our sub run { Ch33.s; Ch33.cs;
    Ch33.s; Ch33.cs;
    is "{Ch33.csh} {Ch33.sh} {@v33.raku}", '[50, 51, 1, 2, 1, 2] [30, 31] [1, 2]', 'shape 34'; } }; Mm33::run;

module Mm34 { our @v34 = 1, 2;
    role In34 { my @v34 = 30, 31;
    method s { 1 };
    method sh { @v34.raku } };
    class Ch34 does In34 { my @v34 = 50, 51;
    method cs { @v34[0]++; 1 };
    method csh { @v34.raku } };
    our sub run { Ch34.s; Ch34.cs;
    Ch34.s; Ch34.cs;
    is "{Ch34.csh} {Ch34.sh} {@v34.raku}", '[52, 51] [30, 31] [1, 2]', 'shape 35'; } }; Mm34::run;

module Mm35 { our @v35 = 1, 2;
    role In35 { method s { 1 };
    method sh { @v35.raku } };
    class Ch35 does In35 { our @v35 = 50, 51;
    method cs { @v35[0]++; 1 };
    method csh { @v35.raku } };
    our sub run { Ch35.s; Ch35.cs;
    Ch35.s; Ch35.cs;
    is "{Ch35.csh} {Ch35.sh} {@v35.raku}", '[52, 51] [1, 2] [1, 2]', 'shape 36'; } }; Mm35::run;

our @v36 = 1, 2;
    role In36 { my @v36 = 30, 31;
    method s { @v36 = 5,6; 1 };
    method sh { @v36.raku } };
    class Ch36 does In36 { our @v36 = 50, 51;
    method cs { 1 };
    method csh { @v36.raku } };
    Ch36.s; Ch36.cs;
    Ch36.s; Ch36.cs;
    is "{Ch36.csh} {Ch36.sh} {@v36.raku}", '[50, 51] [5, 6] [1, 2]', 'shape 37';

our @v37 = 1, 2;
    role In37 { my @v37 = 30, 31;
    method s { (start { @v37.push(3) }).result; 1 };
    method sh { @v37.raku } };
    class Ch37 does In37 { our @v37 = 50, 51;
    method cs { 1 };
    method csh { @v37.raku } };
    Ch37.s; Ch37.cs;
    Ch37.s; Ch37.cs;
    is "{Ch37.csh} {Ch37.sh} {@v37.raku}", '[50, 51] [30, 31, 3, 3] [1, 2]', 'shape 38';

our @v38 = 1, 2;
    role In38 { my @v38 = 30, 31;
    method s { 1 };
    method sh { @v38.raku } };
    class Ch38 does In38 { our @v38 = 50, 51;
    method cs { @v38[0] = 9; 1 };
    method csh { @v38.raku } };
    Ch38.s; Ch38.cs;
    Ch38.s; Ch38.cs;
    is "{Ch38.csh} {Ch38.sh} {@v38.raku}", '[9, 51] [30, 31] [1, 2]', 'shape 39';

our @v39 = 1, 2;
    role In39 { my @v39 = 30, 31;
    method s { 1 };
    method sh { @v39.raku } };
    class Ch39 does In39 { our @v39 = 50, 51;
    method cs { (gather { @v39[0] = 9; take 1 }).eager; 1 };
    method csh { @v39.raku } };
    Ch39.s; Ch39.cs;
    Ch39.s; Ch39.cs;
    is "{Ch39.csh} {Ch39.sh} {@v39.raku}", '[9, 51] [30, 31] [1, 2]', 'shape 40';

module Mm40 { our @v40 = 1, 2;
    role In40 { my @v40 = 30, 31;
    method s { @v40.push(4); 1 };
    method sh { @v40.raku } };
    class Ch40 does In40 { our @v40 = 50, 51;
    method cs { 1 };
    method csh { @v40.raku } };
    our sub run { Ch40.s; Ch40.cs;
    Ch40.s; Ch40.cs;
    is "{Ch40.csh} {Ch40.sh} {@v40.raku}", '[50, 51] [30, 31, 4, 4] [1, 2]', 'shape 41'; } }; Mm40::run;

module Mm41 { our @v41 = 1, 2;
    role In41 { my @v41 = 30, 31;
    method s { (1,2).map({@v41.push($_)}).eager; 1 };
    method sh { @v41.raku } };
    class Ch41 does In41 { our @v41 = 50, 51;
    method cs { 1 };
    method csh { @v41.raku } };
    our sub run { Ch41.s; Ch41.cs;
    Ch41.s; Ch41.cs;
    is "{Ch41.csh} {Ch41.sh} {@v41.raku}", '[50, 51] [30, 31, 1, 2, 1, 2] [1, 2]', 'shape 42'; } }; Mm41::run;

module Mm42 { our @v42 = 1, 2;
    role In42 { my @v42 = 30, 31;
    method s { @v42[0]++; 1 };
    method sh { @v42.raku } };
    class Ch42 does In42 { our @v42 = 50, 51;
    method cs { 1 };
    method csh { @v42.raku } };
    our sub run { Ch42.s; Ch42.cs;
    Ch42.s; Ch42.cs;
    is "{Ch42.csh} {Ch42.sh} {@v42.raku}", '[50, 51] [32, 31] [1, 2]', 'shape 43'; } }; Mm42::run;

module Mm43 { our @v43 = 1, 2;
    role In43 { my @v43 = 30, 31;
    method s { 1 };
    method sh { @v43.raku } };
    class Ch43 does In43 { our @v43 = 50, 51;
    method cs { @v43 = 5,6; 1 };
    method csh { @v43.raku } };
    our sub run { Ch43.s; Ch43.cs;
    Ch43.s; Ch43.cs;
    is "{Ch43.csh} {Ch43.sh} {@v43.raku}", '[5, 6] [30, 31] [1, 2]', 'shape 44'; } }; Mm43::run;

my %v44 = k => 1;
    role In44 { method s { %v44<k>:delete; 1 };
    method sh { %v44.raku } };
    class Ch44 does In44 { my %v44 = k => 50;
    method cs { 1 };
    method csh { %v44.raku } };
    Ch44.s; Ch44.cs;
    Ch44.s; Ch44.cs;
    is "{Ch44.csh} {Ch44.sh} {%v44.raku}", '{:k(50)} {} {}', 'shape 45';

my %v45 = k => 1;
    role In45 { method s { (gather { %v45<k>++; take 1 }).eager; 1 };
    method sh { %v45.raku } };
    class Ch45 does In45 { my %v45 = k => 50;
    method cs { 1 };
    method csh { %v45.raku } };
    Ch45.s; Ch45.cs;
    Ch45.s; Ch45.cs;
    is "{Ch45.csh} {Ch45.sh} {%v45.raku}", '{:k(50)} {:k(3)} {:k(3)}', 'shape 46';

module Mm46 { my %v46 = k => 1;
    role In46 { method s { %v46<k>:delete; 1 };
    method sh { %v46.raku } };
    class Ch46 does In46 { my %v46 = k => 50;
    method cs { 1 };
    method csh { %v46.raku } };
    our sub run { Ch46.s; Ch46.cs;
    Ch46.s; Ch46.cs;
    is "{Ch46.csh} {Ch46.sh} {%v46.raku}", '{:k(50)} {} {}', 'shape 47'; } }; Mm46::run;

module Mm47 { my %v47 = k => 1;
    role In47 { method s { (gather { %v47<k>++; take 1 }).eager; 1 };
    method sh { %v47.raku } };
    class Ch47 does In47 { my %v47 = k => 50;
    method cs { 1 };
    method csh { %v47.raku } };
    our sub run { Ch47.s; Ch47.cs;
    Ch47.s; Ch47.cs;
    is "{Ch47.csh} {Ch47.sh} {%v47.raku}", '{:k(50)} {:k(3)} {:k(3)}', 'shape 48'; } }; Mm47::run;

my %v48 = k => 1;
    role In48 { method s { 1 };
    method sh { %v48.raku } };
    class Ch48 does In48 { our %v48 = k => 50;
    method cs { %v48<a> = 3; 1 };
    method csh { %v48.raku } };
    Ch48.s; Ch48.cs;
    Ch48.s; Ch48.cs;
    is "{Ch48.csh} {Ch48.sh} {%v48.raku}", '{:a(3), :k(50)} {:k(1)} {:k(1)}', 'shape 49';

module Mm49 { my %v49 = k => 1;
    role In49 { method s { 1 };
    method sh { %v49.raku } };
    class Ch49 does In49 { our %v49 = k => 50;
    method cs { (gather { %v49<k>++; take 1 }).eager; 1 };
    method csh { %v49.raku } };
    our sub run { Ch49.s; Ch49.cs;
    Ch49.s; Ch49.cs;
    is "{Ch49.csh} {Ch49.sh} {%v49.raku}", '{:k(52)} {:k(1)} {:k(1)}', 'shape 50'; } }; Mm49::run;

module Mm50 { my %v50 = k => 1;
    role In50 { my %v50 = k => 30;
    method s { (1,2).map({%v50{$_} = $_}).eager; 1 };
    method sh { %v50.raku } };
    class Ch50 does In50 { our %v50 = k => 50;
    method cs { 1 };
    method csh { %v50.raku } };
    our sub run { Ch50.s; Ch50.cs;
    Ch50.s; Ch50.cs;
    is "{Ch50.csh} {Ch50.sh} {%v50.raku}", '{:k(50)} {"1" => 1, "2" => 2, :k(30)} {:k(1)}', 'shape 51'; } }; Mm50::run;

our %v51 = k => 1;
    role In51 { method s { %v51<a> = 3; 1 };
    method sh { %v51.raku } };
    class Ch51 does In51 { my %v51 = k => 50;
    method cs { 1 };
    method csh { %v51.raku } };
    Ch51.s; Ch51.cs;
    Ch51.s; Ch51.cs;
    is "{Ch51.csh} {Ch51.sh} {%v51.raku}", '{:k(50)} {:a(3), :k(1)} {:a(3), :k(1)}', 'shape 52';

our %v52 = k => 1;
    role In52 { method s { (1,2).map({%v52{$_} = $_}).eager; 1 };
    method sh { %v52.raku } };
    class Ch52 does In52 { my %v52 = k => 50;
    method cs { 1 };
    method csh { %v52.raku } };
    Ch52.s; Ch52.cs;
    Ch52.s; Ch52.cs;
    is "{Ch52.csh} {Ch52.sh} {%v52.raku}", '{:k(50)} {"1" => 1, "2" => 2, :k(1)} {"1" => 1, "2" => 2, :k(1)}', 'shape 53';

module Mm53 { our %v53 = k => 1;
    role In53 { method s { %v53<a> = 3; 1 };
    method sh { %v53.raku } };
    class Ch53 does In53 { my %v53 = k => 50;
    method cs { 1 };
    method csh { %v53.raku } };
    our sub run { Ch53.s; Ch53.cs;
    Ch53.s; Ch53.cs;
    is "{Ch53.csh} {Ch53.sh} {%v53.raku}", '{:k(50)} {:a(3), :k(1)} {:a(3), :k(1)}', 'shape 54'; } }; Mm53::run;

module Mm54 { our %v54 = k => 1;
    role In54 { method s { (1,2).map({%v54{$_} = $_}).eager; 1 };
    method sh { %v54.raku } };
    class Ch54 does In54 { my %v54 = k => 50;
    method cs { 1 };
    method csh { %v54.raku } };
    our sub run { Ch54.s; Ch54.cs;
    Ch54.s; Ch54.cs;
    is "{Ch54.csh} {Ch54.sh} {%v54.raku}", '{:k(50)} {"1" => 1, "2" => 2, :k(1)} {"1" => 1, "2" => 2, :k(1)}', 'shape 55'; } }; Mm54::run;

module Mm55 { our %v55 = k => 1;
    role In55 { my %v55 = k => 30;
    method s { %v55<a> = 3; 1 };
    method sh { %v55.raku } };
    class Ch55 does In55 { my %v55 = k => 50;
    method cs { 1 };
    method csh { %v55.raku } };
    our sub run { Ch55.s; Ch55.cs;
    Ch55.s; Ch55.cs;
    is "{Ch55.csh} {Ch55.sh} {%v55.raku}", '{:k(50)} {:a(3), :k(30)} {:k(1)}', 'shape 56'; } }; Mm55::run;

module Mm56 { our %v56 = k => 1;
    role In56 { my %v56 = k => 30;
    method s { (gather { %v56<k>++; take 1 }).eager; 1 };
    method sh { %v56.raku } };
    class Ch56 does In56 { my %v56 = k => 50;
    method cs { 1 };
    method csh { %v56.raku } };
    our sub run { Ch56.s; Ch56.cs;
    Ch56.s; Ch56.cs;
    is "{Ch56.csh} {Ch56.sh} {%v56.raku}", '{:k(50)} {:k(32)} {:k(1)}', 'shape 57'; } }; Mm56::run;

module Mm57 { our %v57 = k => 1;
    role In57 { my %v57 = k => 30;
    method s { 1 };
    method sh { %v57.raku } };
    class Ch57 does In57 { my %v57 = k => 50;
    method cs { %v57<k>:delete; 1 };
    method csh { %v57.raku } };
    our sub run { Ch57.s; Ch57.cs;
    Ch57.s; Ch57.cs;
    is "{Ch57.csh} {Ch57.sh} {%v57.raku}", '{} {:k(30)} {:k(1)}', 'shape 58'; } }; Mm57::run;

module Mm58 { our %v58 = k => 1;
    role In58 { my %v58 = k => 30;
    method s { 1 };
    method sh { %v58.raku } };
    class Ch58 does In58 { my %v58 = k => 50;
    method cs { (start { %v58<q> = 1 }).result; 1 };
    method csh { %v58.raku } };
    our sub run { Ch58.s; Ch58.cs;
    Ch58.s; Ch58.cs;
    is "{Ch58.csh} {Ch58.sh} {%v58.raku}", '{:k(50), :q(1)} {:k(30)} {:k(1)}', 'shape 59'; } }; Mm58::run;

module Mm59 { our %v59 = k => 1;
    role In59 { method s { 1 };
    method sh { %v59.raku } };
    class Ch59 does In59 { our %v59 = k => 50;
    method cs { (gather { %v59<k>++; take 1 }).eager; 1 };
    method csh { %v59.raku } };
    our sub run { Ch59.s; Ch59.cs;
    Ch59.s; Ch59.cs;
    is "{Ch59.csh} {Ch59.sh} {%v59.raku}", '{:k(52)} {:k(1)} {:k(1)}', 'shape 60'; } }; Mm59::run;

our %v60 = k => 1;
    role In60 { my %v60 = k => 30;
    method s { %v60 = z => 1; 1 };
    method sh { %v60.raku } };
    class Ch60 does In60 { our %v60 = k => 50;
    method cs { 1 };
    method csh { %v60.raku } };
    Ch60.s; Ch60.cs;
    Ch60.s; Ch60.cs;
    is "{Ch60.csh} {Ch60.sh} {%v60.raku}", '{:k(50)} {:z(1)} {:k(1)}', 'shape 61';

our %v61 = k => 1;
    role In61 { my %v61 = k => 30;
    method s { (start { %v61<q> = 1 }).result; 1 };
    method sh { %v61.raku } };
    class Ch61 does In61 { our %v61 = k => 50;
    method cs { 1 };
    method csh { %v61.raku } };
    Ch61.s; Ch61.cs;
    Ch61.s; Ch61.cs;
    is "{Ch61.csh} {Ch61.sh} {%v61.raku}", '{:k(50)} {:k(30), :q(1)} {:k(1)}', 'shape 62';

our %v62 = k => 1;
    role In62 { my %v62 = k => 30;
    method s { 1 };
    method sh { %v62.raku } };
    class Ch62 does In62 { our %v62 = k => 50;
    method cs { %v62 = z => 1; 1 };
    method csh { %v62.raku } };
    Ch62.s; Ch62.cs;
    Ch62.s; Ch62.cs;
    is "{Ch62.csh} {Ch62.sh} {%v62.raku}", '{:z(1)} {:k(30)} {:k(1)}', 'shape 63';

our %v63 = k => 1;
    role In63 { my %v63 = k => 30;
    method s { 1 };
    method sh { %v63.raku } };
    class Ch63 does In63 { our %v63 = k => 50;
    method cs { (start { %v63<q> = 1 }).result; 1 };
    method csh { %v63.raku } };
    Ch63.s; Ch63.cs;
    Ch63.s; Ch63.cs;
    is "{Ch63.csh} {Ch63.sh} {%v63.raku}", '{:k(50), :q(1)} {:k(30)} {:k(1)}', 'shape 64';

module Mm64 { our %v64 = k => 1;
    role In64 { my %v64 = k => 30;
    method s { %v64 = z => 1; 1 };
    method sh { %v64.raku } };
    class Ch64 does In64 { our %v64 = k => 50;
    method cs { 1 };
    method csh { %v64.raku } };
    our sub run { Ch64.s; Ch64.cs;
    Ch64.s; Ch64.cs;
    is "{Ch64.csh} {Ch64.sh} {%v64.raku}", '{:k(50)} {:z(1)} {:k(1)}', 'shape 65'; } }; Mm64::run;

module Mm65 { our %v65 = k => 1;
    role In65 { my %v65 = k => 30;
    method s { (start { %v65<q> = 1 }).result; 1 };
    method sh { %v65.raku } };
    class Ch65 does In65 { our %v65 = k => 50;
    method cs { 1 };
    method csh { %v65.raku } };
    our sub run { Ch65.s; Ch65.cs;
    Ch65.s; Ch65.cs;
    is "{Ch65.csh} {Ch65.sh} {%v65.raku}", '{:k(50)} {:k(30), :q(1)} {:k(1)}', 'shape 66'; } }; Mm65::run;

module Mm66 { our %v66 = k => 1;
    role In66 { my %v66 = k => 30;
    method s { 1 };
    method sh { %v66.raku } };
    class Ch66 does In66 { our %v66 = k => 50;
    method cs { %v66 = z => 1; 1 };
    method csh { %v66.raku } };
    our sub run { Ch66.s; Ch66.cs;
    Ch66.s; Ch66.cs;
    is "{Ch66.csh} {Ch66.sh} {%v66.raku}", '{:z(1)} {:k(30)} {:k(1)}', 'shape 67'; } }; Mm66::run;

module Mm67 { our %v67 = k => 1;
    role In67 { my %v67 = k => 30;
    method s { 1 };
    method sh { %v67.raku } };
    class Ch67 does In67 { our %v67 = k => 50;
    method cs { (start { %v67<q> = 1 }).result; 1 };
    method csh { %v67.raku } };
    our sub run { Ch67.s; Ch67.cs;
    Ch67.s; Ch67.cs;
    is "{Ch67.csh} {Ch67.sh} {%v67.raku}", '{:k(50), :q(1)} {:k(30)} {:k(1)}', 'shape 68'; } }; Mm67::run;
