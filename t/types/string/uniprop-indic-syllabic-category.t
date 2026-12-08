use Test;

plan 6;

is 0x11052.uniprop('Indic_Syllabic_Category'), 'Brahmi_Joining_Number', 'Brahmi joining number';
is 0x0915.uniprop('Indic_Syllabic_Category'), 'Consonant', 'DEVANAGARI LETTER KA';
is 0x094D.uniprop('InSC'), 'Virama', 'short alias InSC';
is 0x0905.uniprop('Indic_Syllabic_Category'), 'Vowel_Independent', 'DEVANAGARI LETTER A';
is 'a'.uniprop('Indic_Syllabic_Category'), 'Other', 'default value is Other';
is 0x10FFFF.uniprop('Indic_Syllabic_Category'), 'Other', 'last codepoint';
