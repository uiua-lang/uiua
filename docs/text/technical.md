# Technical Details

## The Interpreter

The Uiua interpreter is written in Rust.

Uiua code is compiled into an IR tree assembly. This assembly is then usually immediately executed by the interpreter.

Built-in functions are implemented in Rust so they can be as fast as possible. User-defined functions are passed around as IR trees.

## Arrays

Values are implemented as Rust `enum`s, where each variant contains a different array type.

While the language itself only has 4 types, the interpreter can have 1 extra: a byte array. IO streams and some operations which have boolean results return byte arrays for space efficiency.

Array elements are stored in a reference-counted contiguous-memory container I call a *CowSlice* or clone-on-write slice. When an array is modified, its data is only copied if it is shared with another array. In addition, pulling out the rows of an array only increments the reference count of the data, and the row arrays have modified shapes and data offsets.

Array shapes are stored in a special array type that only allocates when there are more than 3 items.

## The Website

The Uiua website is written using the [Leptos](https://leptos.dev/) framework and hosted on GitHub pages.

Leptos compiles to webassembly, which allows the entire Uiua interpreter to be compiled and used by the site's editor.

The online editor is implemented as a `contenteditable` div with lots of custom behaviors.
