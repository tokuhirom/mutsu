use Test;

# A string seed steps towards a numeric endpoint, and four or more seeds are
# judged by the last three (#23507).
plan 11;

is ("5" ... 7).join(','), '5,6,7', 'a string counts up to a number';
is ("5" ... 3).join(','), '5,4,3', 'and down to one';
is ("1" ... 12).elems, 12, 'and stops at a number of more digits';
is ("b" ... Inf).head(3).join, 'bcd', 'Inf sorts after any string';
throws-like { ("a" ... 5).elems }, Exception, message => 'Decrement out of range',
    'a string after the number runs out of predecessors';
throws-like { ("c" ... 1).elems }, Exception, message => 'Decrement out of range',
    'also when it can step down first';

throws-like { (1, 2, 4, 7 ... 3).elems }, X::Sequence::Deduction, from => '2,4,7',
    'the last three of four seeds must have a pattern';
throws-like { (1, 2, 3, 5, 9 ... 30).elems }, X::Sequence::Deduction, from => '3,5,9',
    'and of five';
is (9, 1, 2, 3 ... 6).join(','), '9,1,2,3,4,5,6', 'an arithmetic end of the seeds continues';
is (9, 1, 2, 4 ... 16).join(','), '9,1,2,4,8,16', 'and a geometric one';
is ("a" ... "e").join, 'abcde', 'a string endpoint is unchanged';
