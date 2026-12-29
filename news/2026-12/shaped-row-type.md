Rows of multidimensional arrays report `Array::ShapedView` through
`.^name` and `.WHAT`, including typed and native rows. Calling `.Array`
on a native row produces a copy with the native array type (#24916).
