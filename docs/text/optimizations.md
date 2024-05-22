# Optimizations

The Uiua interpreter contains a number of optimizations that you can take advantage of to improve the performance of your code.

## Pervasive Functions

All pervasive functions run on arrays in hot loops that should have performance comparable to an implementation in a language like C or Rust. This includes all mathematical and comparison functions.

The interpreter does its best to re-use allocated memory when possible instead of copying. Arrays are reference-counted, so an array's memory is only copied when it is modified *and* a duplicate exists somewhere. Duplicating an array with [on]()/[by]()/etc does not copy actual array memory. It only copies pointers and increments reference counts.

In this example, only the last line results in a copy:

```uiua norun
+1 ⇡10
˙× ⇡10
×+1⇡10⇡10
+1⊸⇡10
```

Using pervasive functions whenever possible, on the largest arrays possible, is the best way to get good performance out of Uiua.

## Iterating Modifiers

The modifiers [reduce](), [scan](), and [table]() have special-case optimizations when used with certain functions. These optimizations eliminate all interpreter overhead while the loops are running, and are therefore very fast.

This table shows which combinations are optimized:

`ITERATING MODIFIER OPTIMIZATIONS TABLE`

Note that these optimizations only apply to [table]() when one or both of the input arrays is rank 0 or 1, *or* if they have the same row shapes.

The pattern `/``F``⊞``G` is optimized to use much less memory and run much faster than the naive implementation. This only occurs when both functions have signature `|2.1`. Rather than creating the entire table and then reducing it, each reduced row is generated as it is needed.

On top of this, particular combinations of `F` and `G` are optimized to eliminate all interpreter overhead. All combinations of the following functions are optimized:

`REDUCE TABLE OPTIMIZATIONS TABLE`

## [rows]()

When used inside [rows](), some functions have special-case implementations that operate on the whole array at once. This avoids the interpreter overhead inherent to [rows]().

In addition to all pervasive functions, the following functions are optimized when used inside [rows]():

`ROWS OPTIMIZATIONS TABLES`

This optimization applies not just to [rows](), but also [stencil](), `≡≡`, `≡≡≡`, etc.

Sequences of these functions inside a [rows]() are also optimized, including sections nested in different numbers of [rows](). [box]() and `°□` are only optimized when used alone.

## Complexity

Some combinations of functions are special-cased in the interpreter to run in less time complexity or in fewer operations than is implied by each function individually.

This table shows how various combinations of functions are optimized:

`COMPLEXITY OPTIMIZATIONS TABLE`

## Sortedness Flags

The interpreter can sometimes mark arrays as being sorted up and/or down. These flags allow certain short-circuiting or optimized behavior for some algorithms.

Sortedness flags are set when:

- An inline array with all-constant values (i.e `1_2_3` or `[7 6 6 4]`) is already sorted at compile time.
- The [sort]() function is used.
- The [where]() function is used.
- A range is generated with [range]() or [un]()[shape]().
- An array is passed to `\↧` or `\↥`.
- Two arrays are [couple]()d.
- [reshape]() is called with at least one scalar argument.

The default behavior of most primitives is to clear sortedness flags. However, sortedness flags are maintained in these cases:

- A sorted array is [¯]()d.
- A sorted array is [sign]()ed.
- A sorted array is [floor]()ed, [ceiling]()ed, or [round]()ed.
- Two sorted arrays are [add]()ed.
- A sorted array is passed to [add]() or [subtract]() along with a scalar.
- A sorted array is [multiply]()d or [÷]()d with a scalar. The sort flags will be swapped if the scalar is negative.
- A sorted array is passed to [minimum]() or [maximum]() along with a scalar.
- A sorted array is [reverse]()d. The sort flags will be swapped.
- A sorted array is [deduplicate]()d or [classify]()d.
- A sorted array is [un]()[keep]()d.
- Two sorted arrays are passed to [select]().
- A sorted array is passed as the second argument to [keep](), [take](), or [drop]() (without a [fill]() value).
- Two sorted arrays are [join]()ed appropriately.

Sortedness flags are used to improve the performance of:

- [sort]()
- [rise]() and [fall]()
- [first]()[rise]() and [last]()[fall]()
- [deduplicate]() and [classify]()
- `/↧` and `/↥` on rank-1 arrays
- `\↧` and `\↥` on rank-1 arrays
- [memberof]() and [indexin]() when searching for a single row
- The [above](#complexity) optimizations for checking if all rows of an array are the same
- More may be added in the future

## Other Optimizations

- [group]() and [partition]() are optimized to be fast with [length](), [first](), [last]().
- [tuples]() with the following functions:
  - [<]()
  - [≤]()
  - [>]()
  - [≥]()
  - [≠]()
  - [equals]()
  - [match]()
  - `⋅⋅``constant`
  - `⋅⧻`
- The following splitting patterns are optimized for monadic function `F`:
  - `⊜``F``⊸≠`
  - `⊜``F``¬⊸⚇`
