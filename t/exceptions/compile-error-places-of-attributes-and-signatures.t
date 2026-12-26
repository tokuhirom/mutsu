use Test;

# A compile-time error about an attribute, `self` or a parameter names the
# line and the text it is about.

plan 7;

sub refused($code, $message, $line, $post, $desc) {
    subtest $desc => {
        plan 4;
        my $error;
        { EVAL $code; CATCH { default { $error = $_ } } }
        ok $error.defined, 'refused';
        $error = $error.panic if $error.?panic;
        like $error.message, $message, 'the message';
        is $error.line, $line, 'the line';
        ok $error.post.starts-with($post), 'the text it points at'
            or diag $error.post;
    }
}

refused "my \$ok = 1;\nsay \$!x;", /'$!x used where no'/, 2, '$!x', 'an attribute in the mainline';
refused "my \$ok = 1;\nsay self;", /"'self' used where no object"/, 2, 'self', 'self in the mainline';
refused "class A1 \{\n  method m \{ \$!y \}\n\}", /'$!y not declared in class'/, 2, '$!y', 'an undeclared attribute';
refused "class A2 \{\n  method m(:\$!z) \{ \}\n\}", /'$!z not declared in class'/, 2, '$!z', 'an undeclared attribute parameter';
refused "1;\nsub f(\$x, \$x) \{ \}", /'Redeclaration of symbol'/, 2, '', 'a repeated parameter';
refused "1;\nsub f(\$x?, \$y) \{ \}", /'required parameter'/, 2, '', 'a required parameter after an optional one';
refused "1;\nsub f(Int \$x = 'a') \{ \}", /'Default value'/, 2, '', 'a default of the wrong type';
