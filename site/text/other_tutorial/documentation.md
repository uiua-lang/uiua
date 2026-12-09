# Documenting Code

Uiua interprets comments in certain contexts as documentation.

For example, writing a comment directly above a binding will make it the documentation for that binding. A binding's documentation will be show when hovering over any references to it, both on this site and when using the language server [in your native editor](/docs/install#editor-support).

Hover over any of the instances of the name `Avg` in the example below to see the documentation.

```uiua
# Get the average of an array
Avg ← ÷⧻⟜/+
Avg [1 2 7 6]
```

Multiple lines of documentation can be written by using multiple comments.

```uiua
# Remove the first instance of one array from another
# The first array must be one rank lower than the second
RemFirst ← ⍜↻(↘1)⊸˜⋉
RemFirst 1_2 [3_5 1_2 0_2 1_2]
```

If both your binding code and your documentation are short, you can write them on the same line.

```uiua
Avg ← ÷⧻⟜/+ # Average of an array
Avg [1_2 3_4 5_9]
```

If you start a line in a comment with `?`, subsequent words will be interpreted as argument names.

These are handled separately from the rest of the comment, and they will be checked against a function's signature.

```uiua
# Remove the first instance of one array from another
# ? Needle Haystack
RemFirst ← ⍜↻(↘1)⊸˜⋉
```

These names should follow the same conventions as binding names.

```uiua should diag
# Do the thing
# ? x y
Foo ← ≡↻⇡⧻⟜¤
```

The `?` is similar to the [args]() function because the arguments indicate the intended state of the argument list before the function is called.

If you also want to give names to a function's outputs, you can list them in front of the `?`. This lets you read the comment signature right-to-left, the same way as normal Uiua code.

```uiua
# Quotient Remainder ? Divisor Dividend
DivRem ← ⌊⊃÷◿
DivRem 3 7
```

These kinds of comments can also be put at the end of lines. The signature of the line will be checked against the signature specified in the comment.

```uiua should diag
1 2 # A B ?
+⌵  # Sum ? A B
⇡+5 # Res ? Foo Bar
```

These can be put in functions as well.

```uiua
# Get the average of a list
# ? List
Avg ← (
  ⟜/+ # List Sum ? List
  ⧻   # Length ? List
  ÷   # Avg ? Length List
)
```

## `# Ignore!`

The Uiua compiler tells you if you are doing something that can be done in a simpler way or if there is a better code style you could be using via *diagnostics*

```uiua should diag
F ← ¬>
♭₁ [1_2 3_4]
```

`Style` and `Advice` diagnostics are always suppressed in macros, but if you would like to suppress them elsewhere, you can use the `# Ignore!` sematic comment. It disables`Style` and `Advice` diagnostics in the function below or on the same line.

```uiua
# Ignore!
F ← ¬>
♭₁ [1_2 3_4] # Ignore!
```

`Warning` diagnostics cannot be suppressed.

```uiua should diag
0x100000000000001 # Ignore!
```

Long-line diagnostics cannot be suppressed.

## `# Track caller!`

When writing code that other people might use, it is important that error messages point to a useful place. When a function errors, the error message often refers to the base built-in function that emitted the error.

```uiua should fail
F ← +@a
F 5
F @b
```

However, that position in the code might not be useful to the person trying to figure out where they went wrong.

The `# Track caller!` semantic comment tells a function to emit errors at its call site rather than from within. It can be placed either inside the function's body, or on the line just above it.

```uiua should fail
F ← +@a # Track caller!
F 5
F @b
```

Notice the difference in the error messages.

## `# Deprecated!`

The `# Deprecated!` semantic comment causes a warning to be emitted when the function is referenced. It can be placed either inside the function's body, or on the line just above it.

This is useful for making it clear to users that a function is no longer supported, but without breaking their code.

```uiua should diag
# Deprecated!
F ← +2
F 5
```

You can note a suggested replacement after the `!`. This will appear in the warning message.

```uiua should diag
F ← +2 # Deprecated! Use G instead
G ← ×2
F 5
```

`# Deprecated!` works for constants, macros, and modules as well.

```uiua should diag
# Deprecated! Don't use it!
┌─╴Foo
  # Deprecated! It's no good!
  Bar ← 5
└─╴
Foo~Bar
```

## `# External!`

The `# External!` semantic comment marks functions that are provided by Rust code. These functions don't require a Uiua implementation and will show up in the LSP.

This is useful when trying to integrate Uiua into different environments while maintaining editor support.

A signature must be declared.

```uiua
F ← |2 # External!
```

Calling an `# External!` function that hasn't been bound will throw an error.

```uiua should fail
F ← |2 # External!
F 1 2
```

To be compatible with `# External!`, Rust functions should be bound via [`Compiler::create_bind_function`](https://docs.rs/uiua/latest/uiua/struct.Compiler.html#method.create_bind_function).
