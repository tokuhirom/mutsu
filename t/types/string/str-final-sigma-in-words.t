use Test;

# A capital sigma at the end of a word becomes a final sigma.

plan 11;

is 'ΣΑΣ'.lc, 'σας', '.lc';
is 'ΣΑΣ'.wordcase, 'Σας', '.wordcase';
is 'ΣΑΣ'.tclc, 'Σας', '.tclc';
is 'ΣΑΣ ΟΔΟΣ'.lc, 'σας οδος', 'at the end of each word';
is 'ΣΑΣ ΟΔΟΣ'.wordcase, 'Σας Οδος', '.wordcase of two words';
is 'Σ'.lc, 'σ', 'a sigma alone';
is 'ΑΣ1'.lc, 'ας1', 'before a digit';
is 'ΑΣ.'.lc, 'ας.', 'before punctuation';
is '1Σ'.lc, '1σ', 'behind a digit';
is 'ΑΣΣ'.lc, 'ασς', 'two sigmas';
is 'ΑΣΑ'.lc, 'ασα', 'inside a word';
