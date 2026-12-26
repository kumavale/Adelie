# Comments

## Line comments

The characters from `//` to the end of the line are a line comment.

```rust
// this is a comment
println!(1 + 1);  // comment too
```

## Block comments

The characters enclosed in `/*` and `*/` are a block comment.  
Block comments can be nested, and can span several lines.

```rust
/* comment */
/*
    /* comment
       // comment
    */
*/
println!(/* 1 + */ 1);  // 1
```

